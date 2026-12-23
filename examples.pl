/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (C): 2020-2023, SWI-Prolog Solutions b.v.

    This program is free software; you can redistribute it and/or
    modify it under the terms of the GNU General Public License
    as published by the Free Software Foundation; either version 2
    of the License, or (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public
    License along with this library; if not, write to the Free Software
    Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA

    As a special exception, if you link this library with other files,
    compiled with a Free Software compiler, to produce an executable, this
    library does not by itself cause the resulting executable to be covered
    by the GNU General Public License. This exception does not however
    invalidate any other reasons why the executable file might be covered by
    the GNU General Public License.
*/

:- module(examples,
          [ ex_xref/3,                  % Id,Code,XRef
            index_examples/0,
            examples//2,
            example_files/2,            % +Objs, -Files
            example_path/2,             % +File, -Path
            example_text/3,             % +File, -Text, -Approved
            reindex_examples/0
          ]).
:- use_module(library(http/html_write)).
:- use_module(library(filesex)).
:- use_module(library(dcg/high_order)).
:- use_module(library(http/html_head)).
:- use_module(library(aggregate)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(occurs)).
:- use_module(library(ordsets)).
:- use_module(library(pairs)).
:- use_module(library(prolog_code)).
:- use_module(library(solution_sequences)).
:- use_module(library(git)).
:- use_module(library(http/http_dispatch)).
:- use_module(library(option)).
:- use_module(library(http/http_json)).
:- use_module(library(dcg/basics)).
:- use_module(library(settings)).
:- use_module(library(readutil)).
:- use_module(library(uri)).
:- use_module(library(yall)).

:- use_module(wiki).
:- use_module(messages).
:- use_module(webhook).
:- use_module(ex_colour).
:- use_module(source_messages).

:- html_resource(pldoc_examples,
		 [ ordered(true),
                   requires([ jquery,
                              js('examples.js')
			    ]),
		   virtual(true)
		 ]).
:- html_resource(css('examples.css'), [requires([theme])]).

:- setting(github, atom, 'https://github.com/SWI-Prolog/plweb-examples',
           "GitHub repository of the examples").
:- setting(max_used, nonneg, 5,
           "Max examples that only use the predicate shown in full").
:- setting(branch, atom, master,
           "Branch of the examples repository that the site uses").

/** <module> Examples for the manual

Examples are Markdown files in the git repository data/git/examples.
An example is not yet approved (reviewed by a human) if it contains a
line

    <!-- unapproved -->

The site shows such examples marked, with a link to edit them on GitHub,
and lists them at /examples/review.  Approving is done by removing this
line.  The webhook /examples/pull updates the site.

A reviewer can ask for changes with a note, an HTML comment that may
span several lines:

    <!-- review: use a real world data source
         rather than a toy list -->

Notes are removed before the example is shown or served as text and
are listed at /examples/review.
*/

:- multifile
    prolog:doc_object_footer//2.

prolog:doc_object_footer(Objs, Options) -->
    examples(Objs, Options).

%!  examples(+Objs, +Options)
%
%   Include examples for the predicate PI.  Nothing is included when
%   rendering for use outside the server (option server(false)), e.g.,
%   help_text/3.  The plain text documentation in llm_doc.pl adds the
%   Markdown source of the examples instead.

examples(_Objs, Options) -->
    { option(server(false), Options) },
    !.
examples(Objs, _Options) -->
    { example_files(Objs, Grouped),
      Grouped \== [],
      !
    },
    { setting(max_used, Max),
      split_examples(Grouped, Max, Shown, More)
    },
    html_requires(pldoc_examples),
    html_requires(css('examples.css')),
    html(div(class('ex-list'),
             [ h4('Examples'),
               \ex_list(Shown, Objs),
               \ex_more(More, Objs)
             ])).
examples(_,_) -->
    [].

%!  example_files(+Objs, -Files) is det.
%
%   Files is a list File-How for the  examples that relate to one of
%   Objs, most relevant first.  How is  the   set  of  reference types
%   (see rank/2).  Examples that are about one of Objs come first (see
%   about/2), ordered by rank.  The others, which merely use one of Objs,
%   follow, ordered by the density of the use: the number of calls and
%   whether the text mentions the predicate, divided by the number of
%   code lines.  Short examples that use the predicate a lot are easier
%   to learn from than long programs that call it once.

example_files(Objs, Grouped) :-
    index_examples,
    self_pis(Objs, PIs),
    findall(Ex-How, (member(Obj,Objs),example(Obj, Ex, How)), Refs0),
    keysort(Refs0, Refs),
    group_pairs_by_key(Refs, Grouped0),
    maplist(ex_relevance(PIs), Grouped0, Scored),
    sort(1, @>=, Scored, Sorted),
    pairs_values(Sorted, Grouped).

ex_relevance(PIs, File-How0, Key-(File-How)) :-
    sort(How0, How1),
    (   member(PI, PIs),
        about(File, PI)
    ->  ord_add_element(How1, about, How),
        ex_score(File-How, Score),
        Key = 1-Score
    ;   How = How1,
        ex_density(File, PIs, How, Density),
        Key = 0-Density
    ).

%!  ex_density(+File, +PIs, +How, -Density) is det.
%
%   Density is the number of uses of PIs in File per line of code.  A
%   use is a call or the text mentioning one of PIs.

ex_density(File, PIs, How, Density) :-
    (   ex_prop(File, code_lines, Lines0)
    ->  true
    ;   Lines0 = 0
    ),
    aggregate_all(sum(N),
                  ( member(PI, PIs),
                    ex_calls(File, PI, N)
                  ), Calls),
    (   memberchk(reference, How)
    ->  Uses is Calls+1
    ;   Uses = Calls
    ),
    Lines is max(Lines0, 5),
    Density is Uses/Lines.

code_lines(Code, Lines) :-
    split_string(Code, "\n", "", Parts),
    include([S]>>(S \== ""), Parts, NonEmpty),
    length(NonEmpty, Lines).

%!  split_examples(+Ranked, +Max, -Shown, -More) is det.
%
%   Shown are the examples about the predicate and the Max best of
%   those that use it.  More are the remaining examples, listed by
%   title only.  We only split off More if it holds more than two
%   examples.

split_examples(Ranked, Max, Shown, More) :-
    partition([_-How]>>memberchk(about, How), Ranked, About, Used),
    length(Used, Count),
    (   Count > Max+2
    ->  length(Best, Max),
        append(Best, More, Used),
        append(About, Best, Shown)
    ;   Shown = Ranked,
        More = []
    ).

%!  ex_more(+More, +Objs)//
%
%   List the examples that are not shown in full as links to their
%   page, folded.

ex_more([], _) -->
    !.
ex_more(More, _Objs) -->
    { length(More, Count) },
    html(details(class('ex-more'),
                 [ summary(['~D more examples that use it'-[Count]]),
                   ul(\sequence(ex_more_item, More))
                 ])).

ex_more_item(File-How) -->
    { ex_href(File, HREF),
      best_flag(How, Flag),
      ex_prop(File, label, Label)
    },
    html(li([ \ex_flag(Flag),
              a(href(HREF), Label)
            ])).

ex_list([One], Objs) -->
    { One = _File-How,
      memberchk(file, How)
    },
    !,
    ex_html(Objs, ['ex-current'], One).
ex_list(ExList, Objs) -->
    !,
    sequence(ex_html(Objs, []), ExList).

ex_html(Objs, More, File-How) -->
    { best_flag(How, Flag),
      (   Flag == file
      ->  Classes = ['ex-current'|More]
      ;   Classes = More
      )
    },
    html(div(class([ex|Classes]),
             [ div(class('ex-header'),
                   [ \ex_flag(Flag),
                     \ex_title(File, How),
                     \ex_review(File),
                     \ex_authors(File)
                   ]),
               div(class('ex-content'),
                   \ex_content(File, Objs))
             ])).

ex_title(File, _) -->
    { ex_prop(File, title, Title) }, !,
    html(span(class(title), Title)).
ex_title(File, _) -->
    { file_title(File, Title)
    },
    !,
    html(span(class(title), Title)).
ex_title(_, _) -->
    [].

%!  ex_review(+File)//
%
%   Mark examples that are not yet approved and link to the source on
%   GitHub to review or edit the example.

ex_review(File) -->
    { github_edit_url(File, URL) },
    (   { ex_unapproved(File) }
    ->  html(a([ class(['ex-edit', 'ex-review']),
                 href(URL), target('_blank'), rel(noopener),
                 title('Not yet reviewed.  This example passed the \c
                        automatic checks.')
               ], 'review on GitHub'))
    ;   html(a([ class('ex-edit'),
                 href(URL), target('_blank'), rel(noopener),
                 title('Edit this example on GitHub')
               ], 'edit'))
    ).

%!  github_edit_url(+File, -URL) is det.
%
%   URL is the GitHub page to edit the example File.

github_edit_url(File, URL) :-
    setting(github, Repo),
    setting(branch, Branch),
    uri_encoded(path, File, EncFile),
    format(atom(URL), '~w/edit/~w/~w.md', [Repo, Branch, EncFile]).

ex_authors(File) -->
    { ex_prop(File, author, Authors) }, !,
    sequence(ex_author, ", ", Authors).
ex_authors(_) -->
    [].

ex_author(Author) -->
    html(span(class(author), Author)).

ex_flag(Flag) -->
    { label(Flag, Title) },
    html(span([ class(['ex-flag', Flag]),
                title(Title)
              ], '')).

%!  ex_content(+File, +Objs)//
%
%   Emit the example File, shown in the documentation of Objs.  Calls
%   to and references to the predicates of Objs are highlighted.

ex_content(File, Objs) -->
    { ex_file_dom(File, DOM0),
      self_pis(Objs, PIs),
      colour_example(File, PIs, DOM0, DOM1),
      highlight_dom(PIs, DOM1, DOM)
    },
    html(DOM).

%!  example(+PI, -File, -RefType) is nondet.
%
%   Get an example.

example(PI, File, How) :-
    example2(PI, File, How0),
    (   How = How0
    ;   PI = Name/Arity,
        file_base_name(File, Base),
        (   Name == Base
        ->  How = file
        ;   atom_concat(Name, Arity, Base)
        ->  How = file
        )
    ).

example2(PI, File, query) :-
    ex_code(File, _, _, XRef),
    memberchk(PI, XRef.get(query)).
example2(PI, File, called) :-
    ex_code(File, _, _, XRef),
    memberchk(PI, XRef.get(called)).
example2(PI, File, reference) :-
    ex_prop(File, reference, PI).
example2(PI, File, titleref) :-
    ex_prop(File, titleref, PI).

ex_score(_File-Flags, Score) :-
    maplist(rank, Flags, Scores),
    sum_list(Scores, Score).

best_flag(Flags, Flag) :-
    map_list_to_pairs(rank, Flags, Ranked),
    sort(1, >, Ranked, [_Rank-Flag|_]).

rank(file,     1000).
rank(titleref,  100).
rank(about,      50).
rank(query,      30).
rank(called,     20).
rank(reference,   5).

label(file,      'Example file for predicate').
label(titleref,  'Mentioned in the title').
label(about,     'Example about the predicate').
label(query,     'Used in a query').
label(called,    'Called in example').
label(reference, 'Mentioned in comment').

file_title(File, Title) :-
    file_base_name(File, Base),
    atom_codes(Base, Codes),
    (   phrase((string(Name),integer(Arity)), Codes)
    ->  documented(Name/Arity),
        format(string(Title), 'Examples for ~s/~d', [Name, Arity])
    ;   documented(Base/A1),
        documented(Base/A2),
        A1 \== A2
    ->  format(string(Title), 'Examples for ~s/N',  [Base])
    ).

:- multifile
    prolog:doc_object_summary/4.

documented(PI) :-
    prolog:doc_object_summary(PI, _Category, _Section, _Summary).


		 /*******************************
		 *              DB		*
		 *******************************/

%!  ex_code(?File, ?N, ?Size, ?XRef) is nondet.
%!  ex_calls(?File, ?PI, ?Count) is nondet.
%
%   ex_code/4 holds the cross-reference of the N-th code block of File.
%   ex_calls/3: Count is the number of calls to PI in the code blocks
%   of File.

:- dynamic
    ex_code/4,
    ex_calls/3,
    ex_prop/3,
    ex_done/1,
    ex_checked/1.


		 /*******************************
		 *            INDEX		*
		 *******************************/

%!  index_examples is det.
%!  index_examples(+Backlog) is det.
%!  reindex_examples is det.
%
%   Update the example index.  index_examples/1 does not look at the
%   example directories if this was done less than Backlog seconds
%   ago.  Otherwise it reindexes if one of the directories changed
%   after the last indexing.  index_examples/0 is called for every
%   manual page, so it must be cheap if nothing changed.
%
%   @tbd We only have to reprocess modified or new examples.

index_examples :-
    index_examples(60).

index_examples(Backlog) :-
    index_up_to_date(Backlog), !.
index_examples(Backlog) :-
    with_mutex(index_examples, index_examples2(Backlog)).

index_examples2(Backlog) :-
    index_up_to_date(Backlog), !.
index_examples2(_) :-
    transaction(reindex_examples).

reindex_examples :-
    clean_examples,
    do_index_examples.

do_index_examples :-
    log_source_messages(forall(ex_file(File),
                               index_example(File))),
    get_time(Now),
    assertz(ex_done(Now)),
    retractall(ex_checked(_)),
    assertz(ex_checked(Now)).

%   index_up_to_date(+Backlog) is semidet.
%
%   True if the index exists and was checked less than Backlog seconds
%   ago, or none of the example directories changed since the index
%   was created.

index_up_to_date(Backlog) :-
    ex_done(Indexed),
    ex_checked(Last),
    get_time(Now),
    (   Now-Last < Backlog
    ->  true
    ;   \+ ( ex_directory(Dir),
              time_file(Dir, Modified),
              Modified > Indexed
            ),
        retractall(ex_checked(_)),
        assertz(ex_checked(Now))
    ).

clean_examples :-
    retractall(ex_done(_)),
    retractall(ex_code(_,_,_,_)),
    retractall(ex_calls(_,_,_)),
    retractall(ex_prop(_,_,_)).

index_example(File) :-
    example_text(File, Text, Approved),
    example_path(File, Path),
    string_codes(Text, Codes),
    wiki_file_codes_to_dom(Codes, Path, DOM),
    (   Approved == false
    ->  assertz(ex_prop(File, approved, false))
    ;   true
    ),
    index_code(File, DOM),
    (   dom_property(DOM, Prop, Value),
        assertz(ex_prop(File, Prop, Value)),
        fail
    ;   true
    ),
    ex_label(File, Label),
    assertz(ex_prop(File, label, Label)).

%   ex_label(+File, -Label:atom) is det.
%
%   Label is the title of the example as plain text, used for
%   autocompletion and the list of examples.

ex_label(File, Label) :-
    ex_prop(File, title, Title),
    catch(title_text(Title, Text), _, fail),
    !,
    split_string(Text, "", " \t\n", [Stripped]),
    atom_string(Label, Stripped).
ex_label(File, Label) :-
    file_title(File, Title),
    !,
    atom_string(Label, Title).
ex_label(File, File).

index_code(File, DOM) :-
    (   call_nth(( dom_code(DOM, Code, _Attrs),
                   code_xref(Code, XRef)
                 ), N),
        string_length(Code, Len),
        assertz(ex_code(File, N, Len, XRef)),
        fail
    ;   true
    ),
    index_calls(File, DOM).

%   index_calls(+File, +DOM)
%
%   Record the number of code lines and the number of calls to each
%   predicate, used to rank the examples (see ex_density/4).

index_calls(File, DOM) :-
    findall(Code, (dom_code(DOM, Code0, _), text(Code0),
                   text_to_string(Code0, Code)), Codes),
    foldl([C,L0,L]>>(code_lines(C, N), L is L0+N), Codes, 0, Lines),
    assertz(ex_prop(File, code_lines, Lines)),
    findall(PI, ( member(Code, Codes),
                  code_call(Code, [PI|_], _, _),
                  ground(PI)            % not a yall lambda
                ), PIs0),
    msort(PIs0, PIs),
    clumped(PIs, Counts),
    forall(member(PI-Count, Counts),
           assertz(ex_calls(File, PI, Count))).

%!  ex_xref(?Id, -Code, -XRef) is nondet.

ex_xref(File, Code, XRef) :-
    ex_file(File),
    ex_file_dom(File, DOM),
    dom_code(DOM, Code, _Attrs),
    code_xref(Code, XRef).

%!  ex_repo(-Dir) is nondet.
%
%   True when Dir is a toplevel example directory

ex_repo(Dir) :-
    absolute_file_name(examples(.), Dir,
                       [ file_type(directory),
                         access(read),
                         solutions(all)
                       ]).


%!  ex_file(-File) is nondet.
%
%   True when File is the name of an example file

ex_file(File) :-
    ex_repo(ExDir),
    directory_member(ExDir, Path,
                     [ recursive(true),
                       extensions([md]),
                       access(read)
                     ]),
    directory_file_path(ExDir, FileEx, Path),
    \+ not_an_example(FileEx),
    file_name_extension(File, md, FileEx).

%   The repository README, its list of wanted examples and the
%   documentation of its tools are not examples.

not_an_example('README.md').
not_an_example('TODO.md').
not_an_example(File) :-
    sub_atom(File, 0, _, _, 'tools/').

ex_directory(Path) :-
    ex_repo(ExDir),
    (   Path = ExDir
    ;   directory_member(ExDir, Path,
                         [ recursive(true),
                           file_type(directory),
                           hidden(false),
                           exclude_directory('.*')
                         ])
    ).


%!  ex_file_dom(+File, -DOM) is det.

ex_file_dom(File, DOM) :-
    example_text(File, Text, _Approved),
    example_path(File, Path),
    string_codes(Text, Codes),
    wiki_file_codes_to_dom(Codes, Path, DOM).

%!  example_text(+File, -Text:string, -Approved:boolean) is det.
%
%   Text is the Markdown of the example File without the line that
%   marks it as not approved and without review notes.  Approved is
%   `false` if the marker line is present.

example_text(File, Text, Approved) :-
    example_source(File, Text0, Approved, _Notes),
    Text = Text0.

%!  review_notes(+File, -Notes:list(string)) is det.
%
%   Notes is a list of review notes in File.  A review note is an HTML
%   comment that starts with `review:` and may span multiple lines:
%
%       <!-- review: use a real world data source rather
%            than a toy list -->

review_notes(File, Notes) :-
    example_source(File, _, _, Notes).

example_source(File, Text, Approved, Notes) :-
    example_path(File, Path),
    read_file_to_string(Path, Text0, [encoding(utf8)]),
    strip_review_notes(Text0, Text1, Notes),
    split_string(Text1, "\n", "", Lines0),
    exclude(unapproved_line, Lines0, Lines),
    (   Lines == Lines0
    ->  Approved = true
    ;   Approved = false
    ),
    (   Lines == Lines0,
        Notes == []
    ->  Text = Text0
    ;   atomic_list_concat(Lines, '\n', Text2),
        atom_string(Text2, Text)
    ).

unapproved_line(Line) :-
    split_string(Line, "", " \t\r", [Stripped]),
    Stripped == "<!-- unapproved -->".

%!  strip_review_notes(+Text0, -Text, -Notes) is det.
%
%   Remove `<!-- review: ... -->` comments from Text0.  If a note is
%   the only content of its lines, these lines are removed as well.

strip_review_notes(Text0, Text, [Note|Notes]) :-
    sub_string(Text0, B, 4, _, "<!--"),
    sub_string(Text0, B, _, 0, Rest),
    once(sub_string(Rest, E, 3, _, "-->")),
    EC is E+3,
    sub_string(Rest, 0, EC, _, Comment),
    note_text(Comment, Note),
    !,
    sub_string(Text0, 0, B, _, Before0),
    sub_string(Rest, EC, _, 0, After0),
    drop_note_lines(Before0, Before, After0, After),
    string_concat(Before, After, Text1),
    strip_review_notes(Text1, Text, Notes).
strip_review_notes(Text, Text, []).

note_text(Comment, Note) :-
    sub_string(Comment, 4, _, 3, Body0),
    split_string(Body0, "", " \t\r\n", [Body1]),
    string_concat("review:", Body2, Body1),
    split_string(Body2, "\n", " \t\r", Lines),
    atomic_list_concat(Lines, ' ', Note0),
    split_string(Note0, "", " ", [Note]).

%   If the note is on lines of its own, remove these lines.

drop_note_lines(Before0, Before, After0, After) :-
    split_string(Before0, "\n", "", BLines),
    last(BLines, Head),
    split_string(Head, "", " \t", [""]),
    string_length(Head, HL),
    sub_string(Before0, 0, _, HL, Before),
    (   once(sub_string(After0, NL, 1, _, "\n"))
    ->  sub_string(After0, 0, NL, _, Tail),
        NL1 is NL+1,
        sub_string(After0, NL1, _, 0, After)
    ;   Tail = After0,
        After = ""
    ),
    split_string(Tail, "", " \t\r", [""]),
    !.
drop_note_lines(Before, Before, After, After).

%!  ex_unapproved(?File) is nondet.
%
%   True when File is an example that is not yet approved.

ex_unapproved(File) :-
    index_examples,
    ex_prop(File, approved, false).

%!  example_path(+File, -Path) is det.
%
%   Path is the absolute file name of the Markdown source of the
%   example File.

example_path(File, Path) :-
    absolute_file_name(examples(File), Path,
                       [ access(read),
                         extensions([md])
                       ]).

%!  dom_code(+DOM, -Code, -Attrs) is nondet.
%
%

dom_code(DOM, Code, Attrs) :-
    sub_term(pre(Attrs, Code), DOM).

%!  dom_property(+DOM, ?Prop, -ValueDOM) is nondet.

dom_property(DOM, Attr, Val) :-
    (   sub_term(H, DOM),
        title(H, TitleDOM0)
    ->  clean_title(TitleDOM0, TitleDOM),
        (   Attr+Val = title+TitleDOM
        ;   dom_references(TitleDOM0, Refs),
            Attr = titleref,
            member(Val, Refs)
        )
    ).
dom_property(DOM, author, AuthorDOM) :-
    (   sub_term(\tag(author, AuthorDOM), DOM)
    ->  true
    ).
dom_property(DOM, reference, Ref) :-
    dom_references(DOM, Refs),
    member(Ref, Refs).

title(h1(_, TitleDOM), TitleDOM).
title(h1(   TitleDOM), TitleDOM).

clean_title(\predref(PI), \nopredref(PI)) :-
    !.
clean_title(T0, T) :-
    compound(T0),
    !,
    compound_name_arity(T0, Name, Arity),
    compound_name_arity(T, Name, Arity),
    clean_title(1, Arity, T0, T).
clean_title(T,T).

clean_title(I, Arity, T0, T) :-
    I =< Arity,
    !,
    I2 is I+1,
    arg(I, T0, A0),
    arg(I, T, A),
    clean_title(A0, A),
    clean_title(I2, Arity, T0, T).
clean_title(_, _, _, _).

dom_references(DOM, Refs) :-
    findall(Ref, dom_reference(DOM,Ref), Refs0),
    sort(Refs0, Refs).

dom_reference(DOM, Ref) :-
    sub_term(Sub, DOM),
    el_reference(Sub, Ref).

el_reference(\predref(PI), PI).
el_reference(\file(Text, _Path), Lib) :-
    Lib = library(_),
    catch(term_string(Lib, Text),
          error(_,_), fail).

%!  code_xref(+Code, -XRef) is det.
%
%   Cross-reference a code fragment

code_xref(Code, XRef) :-
    setup_call_cleanup(
        open_string(Code, In),
        read_terms(In, Terms),
        close(In)),
    xref_terms(Terms, XRef).

read_terms(In, Terms) :-
    stream_property(In, position(Pos0)),
    catch(read_term(In, Term, []), E, true),
    (   Term == end_of_file
    ->  Terms = []
    ;   var(E)
    ->  Terms = [Term|More],
        read_terms(In, More)
    ;   set_stream_position(In, Pos0),
        skip(In, 0'\n),
        read_terms(In, Terms)
    ).

		 /*******************************
		 *         HIGHLIGHTING		*
		 *******************************/

%!  self_pis(+Objs, -PIs) is det.
%
%   PIs is the sorted list of Name/Arity for the predicates of Objs.

self_pis(Objs, PIs) :-
    convlist(highlight_pi, Objs, PIs0),
    sort(PIs0, PIs).

%!  highlight_dom(+PIs, +DOM0, -DOM) is det.
%
%   Highlight the references to the predicates PIs in the text of an
%   example and their calls in code blocks that are not coloured by
%   colour_example/4, wrapping both in a `span` of class
%   `ex-self`.

highlight_dom(PIs, DOM0, DOM) :-
    PIs \== [],
    !,
    highlight(PIs, DOM0, DOM).
highlight_dom(_, DOM, DOM).

%   highlight_pi(+Obj, -PI) is semidet.
%
%   PI is the Name/Arity of the predicate Obj.

highlight_pi(_:Obj, PI) :-
    !,
    highlight_pi(Obj, PI).
highlight_pi(Name/Arity, Name/Arity) :-
    atom(Name),
    integer(Arity).
highlight_pi(Name//DCGArity, Name/Arity) :-
    atom(Name),
    integer(DCGArity),
    Arity is DCGArity+2.

highlight(PIs, \predref(PI), span(class('ex-self'), \predref(PI))) :-
    highlight_pi(PI, PI2),
    memberchk(PI2, PIs),
    !.
highlight(PIs, pre(Attrs, Code), pre(Attrs, Parts)) :-
    !,
    (   text(Code),
        code_highlights(Code, PIs, Parts)
    ->  true
    ;   Parts = Code
    ).
highlight(PIs, List0, List) :-
    is_list(List0),
    !,
    maplist(highlight(PIs), List0, List).
highlight(PIs, T0, T) :-
    compound(T0),
    !,
    compound_name_arguments(T0, Name, Args0),
    maplist(highlight(PIs), Args0, Args),
    compound_name_arguments(T, Name, Args).
highlight(_, T, T).

text(Code) :-
    (   atom(Code)
    ;   string(Code)
    ),
    !.

%!  code_highlights(+Code, +PIs, -Parts) is semidet.
%
%   Parts is Code split into strings and highlighted names of calls to
%   PIs.  Fails if Code has no such calls.

code_highlights(Code, PIs, Parts) :-
    text_to_string(Code, String),
    findall(F-T, code_call(String, PIs, F, T), Ranges0),
    sort(Ranges0, Ranges),
    Ranges \== [],
    split_ranges(Ranges, 0, String, Parts).

code_call(String, PIs, F, T) :-
    setup_call_cleanup(
        open_string(String, In),
        read_terms_pos(In, Terms),
        close(In)),
    member(Term-Pos, Terms),
    clause_body(Term, Pos, Body, BodyPos, Type),
    body_call(Type, Body, BodyPos, PIs, F, T).

read_terms_pos(In, Terms) :-
    stream_property(In, position(Pos0)),
    catch(read_term(In, Term, [subterm_positions(Pos)]), E, true),
    (   Term == end_of_file
    ->  Terms = []
    ;   var(E)
    ->  Terms = [Term-Pos|More],
        read_terms_pos(In, More)
    ;   set_stream_position(In, Pos0),
        skip(In, 0'\n),
        read_terms_pos(In, Terms)
    ).

clause_body(Term, _, _, _, _) :-
    var(Term),
    !,
    fail.
clause_body((_:-B), term_position(_,_,_,_,[_,P]), B, P, goal).
clause_body((:-B),  term_position(_,_,_,_,[P]),   B, P, goal).
clause_body((?-B),  term_position(_,_,_,_,[P]),   B, P, goal).
clause_body((_-->B), term_position(_,_,_,_,[_,P]), B, P, dcg).

body_call(goal, B, P, PIs, F, T) :-
    goal_call(B, P, PIs, F, T).
body_call(dcg, B, P, PIs, F, T) :-
    dcg_call(B, P, PIs, F, T).

%   goal_call(+Goal, +Pos, +PIs, -From, -To) is nondet.
%
%   From-To is the position of the name of a call to one of PIs in
%   Goal, called as a goal.

goal_call(G, parentheses_term_position(_,_,P), PIs, F, T) :-
    !,
    goal_call(G, P, PIs, F, T).
goal_call(G, _, _, _, _) :-
    \+ callable(G),
    !,
    fail.
goal_call(_:G, term_position(_,_,_,_,[_,P]), PIs, F, T) :-
    !,
    goal_call(G, P, PIs, F, T).
goal_call(_^G, term_position(_,_,_,_,[_,P]), PIs, F, T) :-
    !,                                  % e.g., aggregate_all(count, X^G, C)
    goal_call(G, P, PIs, F, T).
goal_call(G, P, PIs, F, T) :-
    callee_pos(G, P, 0, PIs, F, T).
goal_call(G, term_position(_,_,_,_,ArgsPos), PIs, F, T) :-
    compound(G),
    meta_head(G, Meta),
    compound_name_arguments(G, _, Args),
    compound_name_arguments(Meta, _, Specs),
    nth1(I, Specs, Spec),
    nth1(I, Args, Arg),
    nth1(I, ArgsPos, ArgPos),
    meta_arg_call(Spec, Arg, ArgPos, PIs, F, T).

meta_arg_call(0, A, P, PIs, F, T) :-
    !,
    goal_call(A, P, PIs, F, T).
meta_arg_call(^, A, P, PIs, F, T) :-
    !,
    strip_existential_pos(A, P, G, GP),
    goal_call(G, GP, PIs, F, T).
meta_arg_call(//, A, P, PIs, F, T) :-
    !,
    dcg_call(A, P, PIs, F, T).
meta_arg_call(N, A, P, PIs, F, T) :-
    integer(N),
    N > 0,
    closure_call(A, P, N, PIs, F, T).

strip_existential_pos(G0, P0, G, P) :-
    nonvar(G0),
    G0 = _^G1,
    P0 = term_position(_,_,_,_,[_,P1]),
    !,
    strip_existential_pos(G1, P1, G, P).
strip_existential_pos(G0, parentheses_term_position(_,_,P0), G, P) :-
    !,
    strip_existential_pos(G0, P0, G, P).
strip_existential_pos(G, P, G, P).

closure_call(C, parentheses_term_position(_,_,P), N, PIs, F, T) :-
    !,
    closure_call(C, P, N, PIs, F, T).
closure_call(C, _, _, _, _, _) :-
    var(C),
    !,
    fail.
closure_call(_/L, term_position(_,_,_,_,[_,P]), N, PIs, F, T) :-
    nonvar(L),
    L = (_>>_),
    !,
    closure_call(L, P, N, PIs, F, T).
closure_call(_>>B, term_position(_,_,FF,FT,[_,P]), _, PIs, F, T) :-
    !,
    (   memberchk((>>)/_, PIs),         % yall lambda
        F = FF,
        T = FT
    ;   goal_call(B, P, PIs, F, T)
    ).
closure_call(C, P, N, PIs, F, T) :-
    callee_pos(C, P, N, PIs, F, T).

dcg_call(B, parentheses_term_position(_,_,P), PIs, F, T) :-
    !,
    dcg_call(B, P, PIs, F, T).
dcg_call(B, _, _, _, _) :-
    \+ callable(B),
    !,
    fail.
dcg_call(B, term_position(_,_,_,_,ArgsPos), PIs, F, T) :-
    dcg_control(B, Called),
    !,
    nth1(I, Called, G),
    nth1(I, ArgsPos, P),
    dcg_call(G, P, PIs, F, T).
dcg_call({}(G), brace_term_position(_,_,P), PIs, F, T) :-
    !,
    goal_call(G, P, PIs, F, T).
dcg_call(B, _, _, _, _) :-
    is_list(B),
    !,
    fail.
dcg_call(B, P, PIs, F, T) :-
    callee_pos(B, P, 2, PIs, F, T).

%   callee_pos(+Callee, +Pos, +Extra, +PIs, -From, -To) is semidet.
%
%   True when Callee, called with Extra additional arguments, is one
%   of PIs and From-To is the position of its name.

callee_pos(C, P, Extra, PIs, F, T) :-
    (   atom(C)
    ->  Name = C, Arity0 = 0,
        P = F-T
    ;   compound(C)
    ->  compound_name_arity(C, Name, Arity0),
        P = term_position(_,_,F,T,_)
    ),
    Arity is Arity0+Extra,
    memberchk(Name/Arity, PIs).

split_ranges([], Here, String, Parts) :-
    sub_string(String, Here, _, 0, Rest),
    (   Rest == ""
    ->  Parts = []
    ;   Parts = [Rest]
    ).
split_ranges([F-T|Ranges], Here, String, Parts) :-
    Skip is F-Here,
    Len is T-F,
    sub_string(String, Here, Skip, _, Before),
    sub_string(String, F, Len, _, Name),
    (   Before == ""
    ->  Parts = [span(class('ex-self'), Name)|More]
    ;   Parts = [Before, span(class('ex-self'), Name)|More]
    ),
    split_ranges(Ranges, T, String, More).


		 /*******************************
		 *	        XREF		*
		 *******************************/

%%	xref_terms(+Terms, -XRef:dict) is det.
%
%	Cross-reference a list of terms, returning a dict that contains:
%
%	  - defined:OrdSetOfPI
%	  - called:OrdSetOfPI
%	  - required:OrdSetOfPI
%	  - error:SetOfErrorTerms
%
%	Note that XRef.required is XRef.called \ built-in \XRef.defined.

xref_terms(Terms, Result) :-
    phrase(xref_terms(Terms), Pairs),
    keysort(Pairs, Sorted),
    group_pairs_by_key(Sorted, Grouped),
    maplist(value_to_set, Grouped, GroupedSets),
    dict_pairs(Result0, xref, GroupedSets),
    (   exclude(built_in, Result0.get(called), Called),
        ord_subtract(Called, Result0.get(defined), Required),
        Required \== []
    ->  Result = Result0.put(required, Required)
    ;   Result = Result0
    ).

value_to_set(error-List, error-Set) :- !,
    variant_set(List, Set).
value_to_set(Key-HeadList, Key-PISet) :-
    maplist(pi_head, PIList, HeadList),
    sort(PIList, PISet).

variant_set(List, Set) :-
    list_to_set(List, Set1),
    remove_variants(Set1, Set).

remove_variants([], []).
remove_variants([H|T0], [H|T]) :-
    skip_variants(T0, H, T1),
    remove_variants(T1, T).

skip_variants([H|T0], V, T) :-
    H =@= V, !,
    skip_variants(T0, V, T).
skip_variants(L, _, L).


xref_terms([]) --> [].
xref_terms([(?- Query), Answer|T]) --> {is_answer(Answer)}, !, xref_query(Query), xref_terms(T).
xref_terms([H|T]) --> xref_term(H), xref_terms(T).

xref_term(Var) -->
    { var(Var) }, !.
xref_term((Head :- Body)) --> !,
    xref_head(Head),
    xref_body(Body).
xref_term((Head --> Body)) --> !,
    xref_dcg_head(Head),
    xref_dcg_body(Body).
xref_term((:- Body)) --> !,
    xref_body(Body).
xref_term((?- Query)) --> !,
    xref_query(Query).
xref_term(Head) -->
    xref_head(Head).

xref_head(Term) --> { atom(Term) }, !, [defined-Term].
xref_head(Term) --> { compound(Term), !, most_general_goal(Term,Gen) }, [defined-Gen].
xref_head(Term) --> [ error-type_error(callable, Term) ].

xref_query(Query) -->
    xref_body(Query, query).

xref_body(Body) -->
    xref_body(Body, called).

:- multifile
    prolog:meta_goal/2.
:- dynamic
    prolog:meta_goal/2.

xref_body(Term, _) --> { var(Term) }, !.
xref_body(Term, Ctx) -->
    { prolog:meta_goal(Term, Explicit),
      !,
      most_general_goal(Term, Called)
    },
    [ Ctx-Called ],
    xref_explicit(Explicit, Ctx).
xref_body(Term, Ctx) -->
    { meta_head(Term, Meta), !,
      most_general_goal(Term, Called),
      Term =.. [_|Args],
      Meta =.. [_|Specs]
    },
    [ Ctx-Called ],
    xref_meta(Specs, Args, Ctx).
xref_body(Term, Ctx) --> { atom(Term) }, !, [Ctx-Term].
xref_body(Term, Ctx) --> { compound(Term), !, most_general_goal(Term,Gen) }, [Ctx-Gen].
xref_body(Term, _Ctx) --> [ error-type_error(callable, Term) ].

%   meta_head(+Goal, -Meta) is semidet.
%
%   Meta is the meta_predicate declaration of the predicate Goal calls
%   when it appears in an example, which runs in `user`.  We ask the
%   module that defines the predicate.  This is the module `user`
%   imports it from or, if it is not yet imported, the library that
%   provides it through autoloading.  We load this library without
%   importing from it, so we do not autoload into `user`.

meta_head(Term, Meta) :-
    defining_module(Term, M),
    predicate_property(M:Term, meta_predicate(Meta)).

defining_module(Term, M) :-
    callable(Term),
    functor(Term, Name, Arity),
    (   current_predicate(user:Name/Arity)
    ->  (   predicate_property(user:Term, imported_from(M0))
        ->  M = M0
        ;   M = user
        )
    ;   predicate_property(user:Term, autoload(File))
    ->  use_module(File, []),
        absolute_file_name(File, Path,
                           [ file_type(prolog),
                             access(read)
                           ]),
        source_file_property(Path, module(M))
    ).

xref_meta([], [], _) --> [].
xref_meta([S|ST], [A|AT], Ctx) -->
    xref_meta1(S, A, Ctx),
    xref_meta(ST, AT, Ctx).

xref_meta1(0, A, Ctx) --> !,
    xref_body(A, Ctx).
xref_meta1(^, A0, Ctx) --> !,
    { strip_existential(A0, A) },
    xref_body(A, Ctx).
xref_meta1(N, A0, Ctx) -->
    { integer(N), N > 0, !,
      extend(A0, N, A)
    },
    xref_body(A, Ctx).
xref_meta1(_, _, _) --> [].


xref_dcg_head(Var) -->
    { var(Var) }, !,
    [ error-instantiation_error(Var) ].
xref_dcg_head((A,B)) -->
    { is_list(B) }, !,
    xref_dcg_head(A).
xref_dcg_head(Term) -->
    { atom(Term), !,
      functor(Head, Term, 2)
    },
    [ defined-Head ].
xref_dcg_head(Term) -->
    { compound(Term), !,
      compound_name_arity(Term, Name, Arity0),
      Arity is Arity0+2,
      compound_name_arity(Gen, Name, Arity)
    },
    [ defined-Gen ].
xref_dcg_head(Term) -->
    [ error-type_error(callable, Term) ].

xref_dcg_body(Body) -->
    { var(Body) }, !.
xref_dcg_body(Body) -->
    { dcg_control(Body, Called) }, !,
    xref_dcg_body_list(Called).
xref_dcg_body(Terminal) -->
    { is_list(Terminal) ; string(Terminal) }, !.
xref_dcg_body(Term) -->
    { atom(Term), !,
      functor(Head, Term, 2)
    },
    [ called-Head ].
xref_dcg_body(Term) -->
    { compound(Term), !,
      compound_name_arity(Term, Name, Arity0),
      Arity is Arity0+2,
      compound_name_arity(Gen, Name, Arity)
    },
    [ called-Gen ].
xref_dcg_body(Term) -->
    [ error-type_error(callable, Term) ].

dcg_control((A,B), [A,B]).
dcg_control((A;B), [A,B]).
dcg_control((A->B), [A,B]).
dcg_control((A*->B), [A,B]).
dcg_control(\+(A), [A]).

xref_dcg_body_list([]) --> [].
xref_dcg_body_list([H|T]) --> xref_dcg_body(H), xref_dcg_body_list(T).

xref_explicit([], _) -->
    [].
xref_explicit([G+N|T], Ctx) -->
    !,
    { extend(G,N,G1) },
    xref_body(G1, Ctx),
    xref_explicit(T, Ctx).
xref_explicit([G|T], Ctx) -->
    xref_body(G, Ctx),
    xref_explicit(T, Ctx).



strip_existential(T0, T) :-
    (   var(T0)
    ->  T = T0
    ;   T0 = _^T1
    ->  strip_existential(T1, T)
    ;   T = T0
    ).

extend(T0, N, T) :-
    atom(T0), !,
    length(Args, N),
    T =.. [T0|Args].
extend(T0, N, T) :-
    compound(T0),
    compound_name_arguments(T0, Name, Args0),
    length(Extra, N),
    append(Args0, Extra, Args),
    compound_name_arguments(T, Name, Args).

built_in(PI) :-
    pi_head(PI, Head),
    predicate_property(Head, built_in).

is_answer(Answer) :-
    var(Answer),
    !,
    fail.
is_answer((A;B)) :-
    !,
    is_1answer(A),
    is_answer(B).
is_answer(A) :-
    is_1answer(A).

is_1answer(X) :- var(X), !, fail.
is_1answer(true) :- !.
is_1answer(false) :- !.
is_1answer((A,B)) :-
    !,
    is_binding_or_constraint(A),
    is_1answer(B).
is_1answer(A) :-
    is_binding_or_constraint(A).

is_binding_or_constraint(Var) :-
    var(Var), !,
    fail.
is_binding_or_constraint(Var = _) :-
    !,
    var(Var).                           % often shares with query
is_binding_or_constraint(:-_) :- !, fail.
is_binding_or_constraint(?-_) :- !, fail.
is_binding_or_constraint(_).            % how to find out?


		 /*******************************
		 *            UPDATE		*
		 *******************************/

%!  pull_examples
%
%   Do a git pull on the examples and update the index.

pull_examples :-
    (   ex_repo(ExDir),
        is_git_directory(ExDir),
        git([pull], [directory(ExDir)]),
        fail
    ;   true
    ),
    with_mutex(index_examples, transaction(reindex_examples)).


		 /*******************************
		 *             HTTP		*
		 *******************************/

:- http_handler(root(examples/pull), pull_examples, []).
:- http_handler(root(examples/review), review_examples, []).
:- http_handler(root(examples), http_redirect(moved, root('examples/')),
                []).
:- http_handler(root('examples/'), example_page, [prefix]).

%!  example_page(+Request)
%
%   /examples/ lists all examples.  /examples/File shows the example
%   File, where File is the path of the example in the examples
%   repository without the `.md` extension, e.g., `library/sum3`.

example_page(Request) :-
    memberchk(path_info(PathInfo), Request),
    PathInfo \== '',
    PathInfo \== '/',
    !,
    (   (   atom_concat(/, File0, PathInfo)
        ->  true
        ;   File0 = PathInfo
        ),
        (   file_name_extension(File, md, File0)
        ->  true
        ;   File = File0
        ),
        index_examples,
        ex_prop(File, label, _)
    ->  show_example(File)
    ;   http_404([], Request)
    ).
example_page(_Request) :-
    index_examples,
    findall(File-Label, ex_prop(File, label, Label), Pairs0),
    sort(Pairs0, Pairs),
    length(Pairs, Count),
    aggregate_all(count, ex_prop(_, approved, false), Unapproved),
    reply_html_page(
        examples('SWI-Prolog examples'),
        title('SWI-Prolog examples'),
        [ \html_requires(css('examples.css')),
          h1(class(wiki), 'SWI-Prolog examples'),
          \ex_index_intro(Count, Unapproved),
          \ex_index(Pairs)
        ]).

ex_index_intro(Count, Unapproved) -->
    { setting(github, Repo),
      http_link_to_id(review_examples, [], Review)
    },
    html([ p([ 'The manual shows these ~D examples with the predicates \c
                they use.  Their queries are run by an automatic check \c
                and produce the answers shown.  ~D examples, marked '-
               [Count, Unapproved],
               span(class('ex-unapproved'), unreviewed),
               ', are not yet ', a(href(Review), 'reviewed'),
               ' by a human.  New examples are welcome as pull requests \c
                on the ', a(href(Repo), 'examples repository'), '.'
             ])
         ]).

ex_index(Pairs) -->
    { map_list_to_pairs(ex_section, Pairs, Keyed),
      keysort(Keyed, Sorted),
      group_pairs_by_key(Sorted, Sections)
    },
    sequence(ex_index_section, Sections).

ex_index_section(Section-Pairs) -->
    { ex_section_title(Section, Title) },
    html([ h2(class(wiki), Title),
           ul(class('ex-index'), \sequence(ex_index_item, Pairs))
         ]).

ex_index_item(File-Label) -->
    { ex_href(File, HREF) },
    html(li([ a(href(HREF), Label),
              \ex_index_mark(File)
            ])).

ex_index_mark(File) -->
    { ex_prop(File, approved, false) },
    !,
    html(span(class('ex-unapproved'), unreviewed)).
ex_index_mark(_) -->
    [].

%   ex_section(+File-Label, -Section)
%
%   Section is the directory of File: the first path segment, or the
%   first two for packages/Package.

ex_section(File-_, Section) :-
    atomic_list_concat(Segments, /, File),
    (   Segments = [packages, Pkg, _|_]
    ->  atomic_list_concat([packages, Pkg], /, Section)
    ;   Segments = [Dir, _|_]
    ->  Section = Dir
    ;   Section = ''
    ).

ex_section_title(core,    'Built-in predicates') :- !.
ex_section_title(library, 'Library') :- !.
ex_section_title(usage,   'Combining predicates') :- !.
ex_section_title(Section, Title) :-
    atom_concat('packages/', Pkg, Section),
    !,
    format(string(Title), 'Package ~w', [Pkg]).
ex_section_title('',      'Other') :- !.
ex_section_title(Section, Section).

%!  ex_href(+File, -HREF) is det.
%
%   HREF is the location of the page that shows example File.

ex_href(File, HREF) :-
    http_link_to_id(example_page, path_postfix(File), HREF).

%   show_example(+File)
%
%   Show a single example, with the predicates it is about and a link
%   to review or edit it.

show_example(File) :-
    ex_prop(File, label, Label),
    ex_file_dom(File, DOM0),
    extract_title(DOM0, _, DOM1),
    colour_example(File, [], DOM1, DOM),
    (   ex_prop(File, title, Title)     % without links
    ->  true
    ;   Title = Label
    ),
    http_link_to_id(example_page, path_postfix(''), Index),
    reply_html_page(
        examples('SWI-Prolog examples'),
        title(Label),
        [ \html_requires(pldoc),
          \html_requires(pldoc_examples),
          \html_requires(css('examples.css')),
          div(class('ex-page'),
              [ div(class('ex-nav'),
                    [ a(href(Index), 'All examples'), ' ',
                      \ex_review(File)
                    ]),
                h1(class(wiki), Title),
                \ex_page_predicates(File),
                div(class('ex-content'), DOM)
              ])
        ]).

ex_page_predicates(File) -->
    { findall(PI, about(File, PI), PIs0),
      sort(PIs0, PIs),
      PIs \== []
    },
    !,
    html(p(class('ex-about'), ['Example for ', \review_pis(PIs)])).
ex_page_predicates(_) -->
    [].

%!  review_examples(+Request)
%
%   List the examples that are not yet approved.

review_examples(_Request) :-
    findall(File, ex_unapproved(File), Files0),
    sort(Files0, Files),
    length(Files, Count),
    reply_html_page(
        examples('SWI-Prolog examples'),
        title('Examples awaiting review'),
        [ h1('Examples awaiting review'),
          \review_intro(Count),
          \review_table(Files)
        ]).

review_intro(Count) -->
    { setting(github, Repo) },
    html([ p([ 'The examples below passed the automatic checks: their \c
                queries were run and produce the answers shown.  They are \c
                not yet reviewed by a human.  To approve an example, edit it \c
                on GitHub, check the text and remove the line ',
               code('<!-- unapproved -->'), '.  The site is updated \c
                when the change is pushed to the ',
               a(href(Repo), 'examples repository'), '.'
             ]),
           p([ 'If an example needs more work, keep the marker and add \c
                a note such as ', code('<!-- review: use a real data \c
                source -->'), '.  The note may span several lines.  \c
                Notes are not shown with the example; they are listed \c
                below.'
             ]),
           p('~D examples await review.'-[Count])
         ]).

review_table([]) -->
    !.
review_table(Files) -->
    html(table(class(review),
               [ tr([th('Example'), th('Predicates'), th('')])
               | \review_rows(Files)
               ])).

review_rows([]) --> [].
review_rows([H|T]) --> review_row(H), review_rows(T).

review_row(File) -->
    { github_edit_url(File, Edit),
      findall(PI, about(File, PI), Primary0),
      sort(Primary0, Primary),
      findall(PI, ( appears(File, PI),
                    \+ control(PI),
                    documented(PI)
                  ), All0),
      sort(All0, All),
      ord_subtract(All, Primary, Other),
      review_notes(File, Notes)
    },
    html(tr([ td([ \review_title(File), br([]), code(File),
                   \review_notes_html(Notes)
                 ]),
              td(\review_predicates(Primary, Other)),
              td(a([ href(Edit), target('_blank'), rel(noopener) ],
                   'review on GitHub'))
            ])).

%   Show the predicates the example is about.  The other predicates
%   whose documentation shows the example are folded.

review_predicates(Primary, []) -->
    !,
    review_pis(Primary).
review_predicates(Primary, Other) -->
    { length(Other, Count) },
    html(details(class('review-pis'),
                 [ summary([ \review_pis(Primary),
                             span(class('review-more'),
                                  \more_label(Primary, Count))
                           ]),
                   div(\review_pis(Other))
                 ])).

more_label([], Count) -->
    !,
    html('~D predicates'-[Count]).
more_label(_, Count) -->
    html(' (+~D)'-[Count]).

review_notes_html([]) -->
    !.
review_notes_html(Notes) -->
    html(ul(class('review-notes'), \review_note_items(Notes))).

review_note_items([]) --> [].
review_note_items([H|T]) -->
    html(li(H)),
    review_note_items(T).

review_title(File) -->
    { ex_prop(File, label, Label) }, !,
    { ex_href(File, HREF) },
    html(b(a(href(HREF), Label))).
review_title(_) -->
    [].

review_pis([]) --> [].
review_pis([H|T]) -->
    { format(atom(Obj), '~w', [H]),
      uri_encoded(query_value, Obj, Enc),
      format(atom(HREF), '/pldoc/doc_for?object=~w', [Enc])
    },
    html(a(href(HREF), code(Obj))),
    (   { T == [] }
    ->  []
    ;   html(', '),
        review_pis(T)
    ).

%   The predicates whose documentation shows the example.

appears(File, PI) :-
    used(File, PI).
appears(File, PI) :-
    about(File, PI).

used(File, PI) :-
    ex_code(File, _, _, XRef),
    (   PIs = XRef.get(query)
    ;   PIs = XRef.get(called)
    ),
    member(PI, PIs).
used(File, PI) :-
    ex_prop(File, reference, PI).

%   The predicates an example is about: named after it or mentioned in
%   the title.

about(File, PI) :-
    ex_prop(File, titleref, PI).
about(File, Name/Arity) :-
    file_base_name(File, Base),
    atom_codes(Base, Codes),
    phrase((string(NameCodes), integer(Arity)), Codes),
    atom_codes(Name, NameCodes),
    documented(Name/Arity).
about(File, PI) :-                      % <name>-<topic> or <name>_<topic>
    file_base_name(File, Base),
    (   sub_atom(Base, B, _, _, '-')
    ;   sub_atom(Base, B, _, _, '_')
    ),
    sub_atom(Base, 0, B, _, Name),
    used(File, PI),
    (   PI = Name/_
    ;   PI = Name//_
    ),
    documented(PI).

%   Control constructs appear in almost every example.

control((',')/2).
control((;)/2).
control((->)/2).
control((*->)/2).
control(('|')/2).
control((\+)/1).
control(!/0).

pull_examples(Request) :-
    webhook_authorized(Request),
    call_showing_messages(pull_examples, []).


		 /*******************************
		 *         AUTOCOMPLETE		*
		 *******************************/

:- multifile
    prolog:ac_object/3,
    prolog:doc_object_href/2,
    prolog:doc_object_label_class/3,
    prolog:ac_object_attributes/2.

%   Complete on the titles of the examples.  The titles are taken from
%   the example index, so they are updated with it (e.g., by the
%   webhook /examples/pull).  `name` matches the start of the title,
%   `token` any part of it.

prolog:ac_object(name, Term, Label-example(File)) :-
    index_examples,
    ex_prop(File, label, Label),
    sub_atom_icasechk(Label, 0, Term).
prolog:ac_object(token, Term, Label-example(File)) :-
    index_examples,
    ex_prop(File, label, Label),
    sub_atom_icasechk(Label, _, Term).

prolog:doc_object_href(example(File), HREF) :-
    ex_href(File, HREF).

prolog:doc_object_label_class(example(File), Label, example) :-
    ex_prop(File, label, Label).

prolog:ac_object_attributes(example(_), [tag=example]).

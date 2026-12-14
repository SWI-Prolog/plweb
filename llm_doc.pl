/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (C): 2026, SWI-Prolog Solutions b.v.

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

:- module(plweb_llm_doc,
          [ object_help_url/2           % +Object, -URL
          ]).
:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_parameters)).
:- use_module(library(http/http_cors)).
:- use_module(library(help), [help_text/3, help_apropos/4]).
:- use_module(library(pldoc/man_index), [man_object_property/2]).
:- use_module(library(prolog_code), [pi_head/2]).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(pairs)).
:- use_module(library(error)).
:- use_module(library(dcg/basics)).
:- use_module(library(settings)).
:- use_module(library(uri)).
:- use_module(library(strings)).

:- use_module(examples, [example_files/2, example_text/3]).

/** <module> Documentation for language models

This module serves the manual  as  plain   text,  which  is easier for
language models (and their tools) than the HTML pages.  The text is the
same as what help/1 shows in a terminal and is produced by help_text/3.

  - `/llms.txt` gives an overview, following https://llmstxt.org
  - `/api/help?object=Spec` gives the documentation for a predicate,
    non-terminal, function or C function, followed by the examples
    for it.
  - `/api/help?section=Label` gives a manual section.
  - `/api/examples?object=Spec` gives only the examples.
  - `/api/apropos?q=Text` searches the names and summaries.
*/

:- setting(mcp_url, atom, 'https://ai.swi-prolog.org/mcp',
           "URL of the public MCP server for SWI-Prolog help").
:- setting(public_url, atom, 'https://www.swi-prolog.org',
           "Base URL used in the links of the text documents").
:- setting(max_examples, nonneg, 3,
           "Maximum number of examples added to /api/help").
:- setting(max_examples_all, nonneg, 10,
           "Maximum number of examples returned by /api/examples").

:- http_handler(root('llms.txt'), llms_txt,    []).
:- http_handler(root(api/help),   api_help,    []).
:- http_handler(root(api/apropos), api_apropos, []).
:- http_handler(root(api/examples), api_examples, []).


                /*******************************
                *             HELP             *
                *******************************/

%!  api_help(+Request)
%
%   HTTP handler for `/api/help`.  Parameters are `object`, a predicate
%   indicator or other help/1 notation, or `section`, the label of a
%   manual section, e.g. `tabling`.  The parameter `examples` is one of
%   `best` (default), `none` or `all`.  `best` adds the examples that
%   are about the object (rather than using it), at most `max_examples`,
%   and a line that points at the other examples.

api_help(Request) :-
    cors_enable,
    http_parameters(Request,
                    [ object(ObjText,  [optional(true), string]),
                      section(Section, [optional(true), atom]),
                      examples(ExMode, [ oneof([best,none,all]),
                                         default(best)
                                       ])
                    ]),
    (   nonvar(ObjText)
    ->  (   text_object(ObjText, Spec)
        ->  help_reply(Request, Spec, ObjText, ExMode)
        ;   text_reply(400, "Cannot parse object ~q.  Use e.g., \c
                             append/3, phrase//2 or append.~n", [ObjText])
        )
    ;   nonvar(Section)
    ->  section_label(Section, Label),
        help_reply(Request, section(Label), Section, best)
    ;   text_reply(400, "Missing parameter object or section~n", [])
    ).

help_reply(Request, section(Label), _Query, _ExMode) :-
    man_object_property(section(0, _, Label, _), summary(Title)),
    !,
    text_header,
    format('~s~n', [Title]),
    subsections(Request, section(Label)),
    html_link(Request, section(Label)).
help_reply(Request, Spec, _Query, ExMode) :-
    help_text(Spec, Text, [width(80)]),
    !,
    text_header,
    format('~s', [Text]),
    (   string_concat(_, "\n", Text)
    ->  true
    ;   nl
    ),
    subsections(Request, Spec),
    help_examples(ExMode, Request, Spec),
    html_link(Request, Spec).
help_reply(Request, Spec, Query, _ExMode) :-
    format('Status: 404~n'),
    text_header,
    format('No documentation for ~s~n', [Query]),
    suggestions(Spec, Query, Hits),
    (   Hits \== []
    ->  format('~nDid you mean:~n~n'),
        maplist(print_hit(Request), Hits)
    ;   true
    ).

%!  suggestions(+Spec, +Query, -Hits) is det.
%
%   Hits is a list Obj-Summary of documented objects that are close to
%   Spec: the same name with another arity or a name that is spelled
%   similarly.  If there are none, use apropos search on the name.

suggestions(Spec, Query, Hits) :-
    (   spec_name(Spec, Name)
    ->  findall(Obj-Summary,
                ( man_object_property(Obj, summary(Summary)),
                  obj_name(Obj, ObjName),
                  (   ObjName == Name
                  ->  true
                  ;   dwim_match(Name, ObjName)
                  )
                ),
                Hits0),
        sort(Hits0, Hits1)
    ;   Hits1 = []
    ),
    (   Hits1 == []
    ->  (   spec_name(Spec, Name)
        ->  true
        ;   Name = Query
        ),
        apropos_hits(Name, 5, 0, Hits, _Total)
    ;   first_n(10, Hits1, Hits)
    ).

spec_name(_:Spec, Name) :- !, spec_name(Spec, Name).
spec_name(Name/_, Name) :- !, atom(Name).
spec_name(Name//_, Name) :- !, atom(Name).
spec_name(f(Name/_), Name) :- !, atom(Name).
spec_name(c(Name), Name) :- !, atom(Name).
spec_name(Name, Name) :- atom(Name).

obj_name(Name/_, Name).
obj_name(Name//_, Name).
obj_name(_:Name/_, Name).
obj_name(_:Name//_, Name).
obj_name(f(Name/_), Name).
obj_name(c(Name), Name).

first_n(N, List, Prefix) :-
    length(List, Len),
    (   Len =< N
    ->  Prefix = List
    ;   length(Prefix, N),
        append(Prefix, _, List)
    ).

text_header :-
    format('Content-type: text/plain; charset=UTF-8~n~n').

text_reply(Status, Fmt, Args) :-
    format('Status: ~w~n', [Status]),
    text_header,
    format(Fmt, Args).

%!  text_object(+Text, -Spec) is semidet.
%
%   Parse an object specification as accepted by help/1.  We parse
%   `Name/Arity` and `Name//Arity` ourselves, such that operators need
%   no quotes, e.g. `=../2`.

text_object(Text, Spec) :-
    normalize_space(codes(Codes), Text),
    (   phrase(pi_spec(Spec), Codes)
    ->  true
    ;   catch(term_string(Spec, Text), _, fail),
        valid_spec(Spec)
    ->  true
    ;   atom_codes(Spec, Codes)
    ).

pi_spec(Spec) -->
    string_without(`/`, NameCodes), "//", integer(Arity), eos,
    !,
    { NameCodes \== [],
      atom_codes(Name, NameCodes),
      Spec = Name//Arity
    }.
pi_spec(Name/Arity) -->
    string(NameCodes), "/", integer(Arity), eos,
    { NameCodes \== [],
      \+ append(_, `/`, NameCodes),
      atom_codes(Name, NameCodes)
    }.

valid_spec(Spec) :-
    ground(Spec),
    valid_spec_(Spec).

valid_spec_(Name)              :- atom(Name).
valid_spec_(f(Name/Arity))     :- atom(Name), integer(Arity).
valid_spec_(c(Name))           :- atom(Name).
valid_spec_(M:Spec)            :- atom(M), valid_spec_(Spec).

section_label(Section, Label) :-
    (   (   sub_atom(Section, 0, _, _, 'sec:')
        ;   sub_atom(Section, 0, _, _, 'packages/')
        )
    ->  Label = Section
    ;   atom_concat('sec:', Section, Label)
    ).

%!  subsections(+Request, +Spec) is det.
%
%   If Spec is a manual section, list the sections directly below it.
%   help/1 shows a section without its subsections.

subsections(Request, section(Label)) :-
    man_object_property(section(Level, Num, Label, File), _),
    !,
    findall(Key-sec(SubNum, SubLabel, Title),
            ( subsection(Level, Num, File, SubNum, SubLabel, Title),
              section_key(SubNum, Key)
            ),
            Pairs0),
    (   Pairs0 == []
    ->  true
    ;   sort(Pairs0, Pairs),
        pairs_values(Pairs, Subs),
        format('~nSubsections:~n~n'),
        forall(member(sec(SubNum, SubLabel, Title), Subs),
               ( section_url(Request, SubLabel, URL),
                 format('  - ~w ~s~n    ~w~n', [SubNum, Title, URL])
               ))
    ).
subsections(_, _).

%   Sections of the main manual are   separate HTML files.  A package
%   document is a single file with a level 0 section for the document.

subsection(0, _, File, SubNum, SubLabel, Title) :-
    !,
    man_object_property(section(SubLevel, SubNum, SubLabel, File),
                        summary(Title)),
    SubLevel > 0,
    \+ sub_atom(SubNum, _, _, _, '.').
subsection(Level, Num, File, SubNum, SubLabel, Title) :-
    file_directory_name(File, Dir),
    SubLevel is Level+1,
    atom_concat(Num, '.', Prefix),
    man_object_property(section(SubLevel, SubNum, SubLabel, SubFile),
                        summary(Title)),
    sub_atom(SubNum, 0, _, _, Prefix),
    file_directory_name(SubFile, Dir).

section_key(Num, Key) :-
    atomic_list_concat(Parts, '.', Num),
    maplist(num_part, Parts, Key).

num_part(Atom, Part) :-
    (   atom_number(Atom, Part)
    ->  true
    ;   Part = Atom
    ).

%!  help_examples(+Mode, +Request, +Spec) is det.
%
%   Add the source of the examples for Spec.  The examples are Markdown
%   files that are verified by running them.

help_examples(none, _, _) :-
    !.
help_examples(Mode, Request, Spec) :-
    spec_examples(Spec, Files),
    Files \== [],
    !,
    (   Mode == all
    ->  setting(max_examples_all, Max),
        Show0 = Files
    ;   setting(max_examples, Max),
        include(strong_example, Files, Show0)
    ),
    first_n(Max, Show0, Show),
    length(Files, Count),
    length(Show, Shown),
    (   Show == []
    ->  true
    ;   format('~nExamples (verified by running them; code blocks \c
                marked ```wrong show mistakes to avoid):~n'),
        forall(member(File-How, Show),
               example(Spec, File, How))
    ),
    (   Count > Shown
    ->  More is Count-Shown,
        examples_url(Request, Spec, URL),
        (   Shown == 0
        ->  format('~n~d examples: ~w~n', [More, URL])
        ;   format('~n~d more examples: ~w~n', [More, URL])
        )
    ;   true
    ).
help_examples(_, _, _).

%!  spec_examples(+Spec, -Files) is det.
%
%   Files is a list File-How of examples for Spec, best first.

spec_examples(Spec, Files) :-
    spec_pis(Spec, PIs),
    (   PIs == []
    ->  Files = []
    ;   example_files(PIs, Files)
    ).

%   An example is about the object if it is named after it or the
%   object appears in its title.

strong_example(_File-How) :-
    (   memberchk(file, How)
    ->  true
    ;   memberchk(titleref, How)
    ).

examples_url(Request, Spec, URL) :-
    format(string(Obj), '~w', [Spec]),
    public_url(Request, '/api/examples', [object(Obj)], URL).

%!  api_examples(+Request)
%
%   HTTP handler for `/api/examples?object=Spec`, which returns only the
%   examples for Spec, best first.  Each example says whether it is
%   about Spec or only uses it.

api_examples(Request) :-
    cors_enable,
    setting(max_examples_all, Default),
    http_parameters(Request,
                    [ object(ObjText, [string]),
                      limit(Limit, [between(1, 100), default(Default)])
                    ]),
    (   text_object(ObjText, Spec)
    ->  spec_examples(Spec, Files),
        (   Files == []
        ->  format('Status: 404~n'),
            text_header,
            format('No examples for ~s~n', [ObjText]),
            (   help_text(Spec, _, [])
            ->  object_help_url(Spec, Rel),
                public_url_rel(Request, Rel, URL),
                format('Documentation: ~w~n', [URL])
            ;   true
            )
        ;   first_n(Limit, Files, Show),
            length(Files, Count),
            length(Show, Shown),
            text_header,
            format('Examples for ~s (verified by running them), \c
                    ~d of ~d~n', [ObjText, Shown, Count]),
            format('Code blocks marked ```wrong show mistakes to avoid.~n'),
            forall(member(File-How, Show),
                   example(Spec, File, How))
        )
    ;   text_reply(400, "Cannot parse object ~q.  Use e.g., \c
                         append/3, phrase//2 or append.~n", [ObjText])
    ).

spec_pis(Name/Arity,  [Name/Arity]) :- !.
spec_pis(Name//Arity, [Name//Arity]) :- !.
spec_pis(_:PI, PIs) :- !,
    spec_pis(PI, PIs).
spec_pis(Name, PIs) :-
    atom(Name),
    !,
    findall(PI, name_pi(Name, PI), PIs0),
    sort(PIs0, PIs).
spec_pis(_, []).

name_pi(Name, PI) :-
    man_object_property(PI, summary(_)),
    (   PI = Name/_
    ;   PI = Name//_
    ).

example(Spec, File, How) :-
    example_text(File, Content, _Approved),
    relation(How, Relation),
    format('~n----- example ~w.md (~w ~w) -----~n~n', [File, Relation, Spec]),
    format('~s', [Content]),
    (   string_concat(_, "\n", Content)
    ->  true
    ;   nl
    ).

relation(How, about) :-
    strong_example(_-How),
    !.
relation(How, uses) :-
    (   memberchk(query, How)
    ->  true
    ;   memberchk(called, How)
    ),
    !.
relation(_, mentions).

html_link(Request, Spec) :-
    (   object_html_url(Request, Spec, URL)
    ->  format('~nHTML version: ~w~n', [URL])
    ;   true
    ).

object_html_url(Request, section(Label), URL) :-
    !,
    (   atom_concat('sec:', Plain, Label)
    ->  public_url(Request, '/pldoc/man', [section(Plain)], URL)
    ;   atom_concat('packages/', Doc, Label)
    ->  public_url(Request, '/pldoc/package/', [], Base),
        atom_concat(Base, Doc, URL)
    ).
object_html_url(Request, Spec, URL) :-
    format(atom(Obj), '~w', [Spec]),
    public_url(Request, '/pldoc/doc_for', [object(Obj)], URL).

section_url(Request, Label, URL) :-
    plain_label(Label, Plain),
    public_url(Request, '/api/help', [section(Plain)], URL).

%!  object_help_url(+Object, -URL) is det.
%
%   URL is the (site relative) location of the plain text documentation
%   for Object.

object_help_url(section(_Level, _Num, Label, _File), URL) :-
    !,
    object_help_url(section(Label), URL).
object_help_url(section(Label), URL) :-
    !,
    plain_label(Label, Plain),
    help_path([section(Plain)], URL).
object_help_url(Object, URL) :-
    format(string(String), '~q', [Object]),
    help_path([object(String)], URL).

plain_label(Label, Plain) :-
    (   atom_concat('sec:', Plain, Label)
    ->  true
    ;   Plain = Label
    ).

help_path(Query, URL) :-
    http_location_by_id(api_help, Path),
    uri_query_components(QS, Query),
    uri_components(URL, uri_components(_,_,Path,QS,_)).

public_url(_Request, Path, Query, URL) :-
    setting(public_url, Host),
    uri_query_components(QS, Query),
    uri_components(Rel, uri_components(_,_,Path,QS,_)),
    atom_concat(Host, Rel, URL).


                /*******************************
                *           APROPOS            *
                *******************************/

%!  api_apropos(+Request)
%
%   HTTP handler for `/api/apropos`.  Searches the names and summaries
%   of the manual, as apropos/1.

api_apropos(Request) :-
    cors_enable,
    http_parameters(Request,
                    [ q(Query, [string]),
                      type(Type, [optional(true), atom]),
                      limit(Limit, [between(1, 100), default(20)]),
                      offset(Offset, [nonneg, default(0)])
                    ]),
    (   var(Type)
    ->  Q = Query
    ;   Q = Type:Query
    ),
    apropos_hits(Q, Limit, Offset, Hits, Total),
    text_header,
    (   Hits == []
    ->  format('No matches for ~s~n', [Query])
    ;   length(Hits, Count),
        First is Offset+1,
        Last is Offset+Count,
        format('Matches ~d-~d of ~d for ~s~n~n', [First, Last, Total, Query]),
        maplist(print_hit(Request), Hits),
        (   Last < Total
        ->  format('~nMore: use offset=~d~n', [Last])
        ;   true
        )
    ).

apropos_hits(Query, Limit, Offset, Hits, Total) :-
    findall(Score-(Obj-Summary),
            catch(help_apropos(Query, Obj, Summary, Score), _, fail),
            Pairs),
    sort(1, >=, Pairs, Sorted0),
    pairs_values(Sorted0, Sorted1),
    distinct_objects(Sorted1, Sorted),
    length(Sorted, Total),
    length(Skip, Offset),
    (   append(Skip, Rest, Sorted)
    ->  true
    ;   Rest = []
    ),
    length(Rest, Left),
    Take is min(Limit, Left),
    length(Hits, Take),
    append(Hits, _, Rest).

distinct_objects([], []).
distinct_objects([H|T0], [H|T]) :-
    H = Obj-_,
    exclude(same_object(Obj), T0, T1),
    distinct_objects(T1, T).

same_object(Obj, Obj-_).

print_hit(Request, Obj-Summary) :-
    hit_label(Obj, Label),
    object_help_url(Obj, Rel),
    public_url_rel(Request, Rel, URL),
    (   object_library(Obj, Where)
    ->  format('- ~w  [~w]~n', [Label, Where])
    ;   format('- ~w~n', [Label])
    ),
    format('  ~s~n  ~w~n', [Summary, URL]).

public_url_rel(_Request, Rel, URL) :-
    setting(public_url, Host),
    atom_concat(Host, Rel, URL).

hit_label(section(_Level, Num, _Label, _File), Label) :-
    !,
    format(atom(Label), 'Section ~w', [Num]).
hit_label(Obj, Label) :-
    format(atom(Label), '~q', [Obj]).

%!  object_library(+Object, -Where) is semidet.
%
%   Where tells where to find a predicate: `built-in` or the library
%   to load.

object_library(Obj, 'built-in') :-
    obj_head(Obj, Head),
    predicate_property(system:Head, built_in),
    !.
object_library(Obj, Where) :-
    obj_head(Obj, Head),
    (   predicate_property(user:Head, autoload(File0))
    ->  file_name_extension(File0, pl, File)
    ;   predicate_property(M:Head, exported),
        \+ predicate_property(M:Head, imported_from(_)),
        predicate_property(M:Head, file(File))
    ),
    file_name_on_path(File, library(Lib0)),
    file_name_extension(Lib, _, Lib0),
    !,
    format(atom(Where), 'library(~w)', [Lib]).

obj_head(Name/Arity, Head) :-
    !,
    functor(Head, Name, Arity).
obj_head(Name//DArity, Head) :-
    !,
    Arity is DArity+2,
    functor(Head, Name, Arity).


                /*******************************
                *           LLMS.TXT           *
                *******************************/

%!  llms_txt(+Request)
%
%   Serve `/llms.txt`, an overview of the documentation for language
%   models.

llms_txt(Request) :-
    cors_enable,
    text_header,
    current_prolog_flag(version, V),
    Major is V // 10000,
    Minor is (V // 100) mod 100,
    Patch is V mod 100,
    format(string(Version), '~d.~d.~d', [Major, Minor, Patch]),
    setting(mcp_url, MCP),
    public_url(Request, '/api/help', [object('append/3')], HelpEx),
    public_url(Request, '/api/help', [object(append)], HelpEx2),
    public_url(Request, '/api/examples', [object('append/3')], ExEx),
    public_url(Request, '/api/help', [section(tabling)], SecEx),
    public_url(Request, '/api/apropos', [q('read json')], AproposEx),
    write({|string(Version, HelpEx, HelpEx2, ExEx, SecEx, AproposEx, MCP)||
           |# SWI-Prolog
           |
           |> SWI-Prolog is a free, comprehensive implementation of the
           |> Prolog language, ISO compliant and extended with modules,
           |> tabling, constraints, threads, strings and dicts, and an
           |> extensive library.  This documentation is for version {Version}.
           |
           |The documentation is available as plain text, the same text that
           |`help/1` shows in the Prolog toplevel.  Predicate documentation
           |includes the line that loads the library and verified examples.
           |
           |## Documentation services
           |
           |- [Help for a predicate]({HelpEx}): use `object=Name/Arity`,
           |  `Name//Arity` for a DCG non-terminal, `Name` for all predicates
           |  with that name, `f(Name/Arity)` for an arithmetic function or
           |  `c(Name)` for a C API function.  Example: <{HelpEx2}>
           |- [Examples]({ExEx}): verified usage examples for an object, best
           |  first.  /api/help includes the examples that are about the
           |  object; use `examples=none` or `examples=all` to change this.
           |- [Manual section]({SecEx}): use `section=Label`.  The text lists
           |  the subsections.
           |- [Search]({AproposEx}): searches the names and summaries of the
           |  documentation.  Parameters: `q`, `limit` (default 20), `offset`,
           |  and `type` (one of `predicate`, `function`, `section`,
           |  `c_function`).
           |- MCP server: {MCP} gives the same documentation to MCP clients,
           |  together with tools to inspect source code.
           |
           |}),
    format('## Manual~n~n'),
    forall(manual_section(Num, Label, Title),
           ( section_url(Request, Label, URL),
             format('- [~w ~s](~w)~n', [Num, Title, URL])
           )),
    format('~n## Libraries~n~n'),
    forall(library_section(Num, Label, Title),
           ( section_url(Request, Label, URL),
             format('- [~s](~w)~n', [Title, URL])
           )),
    write({|string||
           |
           |## Packages
           |
           |Packages are part of the distribution, but documented separately.
           |
           |}),
    forall(package_doc(Label, Title),
           ( section_url(Request, Label, URL),
             format('- [~s](~w)~n', [Title, URL])
           )).

%!  package_doc(-Label, -Title) is nondet.
%
%   Enumerate the documents of the packages, ordered by title.

package_doc(Label, Title) :-
    findall(Title-Label,
            man_object_property(section(0, _, Label, _), summary(Title)),
            Pairs0),
    sort(Pairs0, Pairs),
    member(Title-Label, Pairs).

%!  manual_section(-Num, -Label, -Title) is nondet.
%
%   Enumerate the chapters of the main manual in order.

manual_section(Num, Label, Title) :-
    manual_dir(Dir),
    findall(Key-s(Num, Label, Title),
            ( man_object_property(section(1, Num, Label, File),
                                  summary(Title)),
              file_directory_name(File, Dir),
              section_key(Num, Key)
            ),
            Pairs0),
    sort(Pairs0, Pairs),
    member(_-s(Num, Label, Title), Pairs).

%!  library_section(-Num, -Label, -Title) is nondet.
%
%   Enumerate the sections of the appendix "The SWI-Prolog library".

library_section(Num, Label, Title) :-
    manual_dir(Dir),
    man_object_property(section(1, Chapter, 'sec:libpl', _), _),
    !,
    atom_concat(Chapter, '.', Prefix),
    findall(Key-s(Num, Label, Title),
            ( man_object_property(section(2, Num, Label, File),
                                  summary(Title)),
              sub_atom(Num, 0, _, _, Prefix),
              file_directory_name(File, Dir),
              section_key(Num, Key)
            ),
            Pairs0),
    sort(Pairs0, Pairs),
    member(_-s(Num, Label, Title), Pairs).

manual_dir(Dir) :-
    man_object_property(section(_, _, 'sec:tabling', File), _),
    !,
    file_directory_name(File, Dir).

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

:- use_module(examples, [example_files/2, example_path/2]).

/** <module> Documentation for language models

This module serves the manual  as  plain   text,  which  is easier for
language models (and their tools) than the HTML pages.  The text is the
same as what help/1 shows in a terminal and is produced by help_text/3.

  - `/llms.txt` gives an overview, following https://llmstxt.org
  - `/api/help?object=Spec` gives the documentation for a predicate,
    non-terminal, function or C function, followed by the examples
    for it.
  - `/api/help?section=Label` gives a manual section.
  - `/api/apropos?q=Text` searches the names and summaries.
*/

:- setting(mcp_url, atom, 'https://mcp.swi-prolog.org/mcp',
           "URL of the public MCP server for SWI-Prolog help").
:- setting(public_url, atom, 'https://www.swi-prolog.org',
           "Base URL used in the links of the text documents").
:- setting(max_examples, nonneg, 3,
           "Maximum number of examples added to /api/help").

:- http_handler(root('llms.txt'), llms_txt,    []).
:- http_handler(root(api/help),   api_help,    []).
:- http_handler(root(api/apropos), api_apropos, []).


                /*******************************
                *             HELP             *
                *******************************/

%!  api_help(+Request)
%
%   HTTP handler for `/api/help`.  Parameters are `object`, a predicate
%   indicator or other help/1 notation, or `section`, the label of a
%   manual section, e.g. `tabling`.

api_help(Request) :-
    cors_enable,
    http_parameters(Request,
                    [ object(ObjText,  [optional(true), string]),
                      section(Section, [optional(true), atom])
                    ]),
    (   nonvar(ObjText)
    ->  (   text_object(ObjText, Spec)
        ->  help_reply(Request, Spec, ObjText)
        ;   text_reply(400, "Cannot parse object ~q.  Use e.g., \c
                             append/3, phrase//2 or append.~n", [ObjText])
        )
    ;   nonvar(Section)
    ->  section_label(Section, Label),
        help_reply(Request, section(Label), Section)
    ;   text_reply(400, "Missing parameter object or section~n", [])
    ).

help_reply(Request, section(Label), _Query) :-
    man_object_property(section(0, _, Label, _), summary(Title)),
    !,
    text_header,
    format('~s~n', [Title]),
    subsections(Request, section(Label)),
    html_link(Request, section(Label)).
help_reply(Request, Spec, _Query) :-
    help_text(Spec, Text, [width(80)]),
    !,
    text_header,
    format('~s', [Text]),
    (   string_concat(_, "\n", Text)
    ->  true
    ;   nl
    ),
    subsections(Request, Spec),
    examples(Spec),
    html_link(Request, Spec).
help_reply(Request, Spec, Query) :-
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

%!  examples(+Spec) is det.
%
%   Add the source of the examples for Spec.  The examples are Markdown
%   files that are verified by running them.

examples(Spec) :-
    spec_pis(Spec, PIs),
    PIs \== [],
    example_files(PIs, Files0),
    Files0 \== [],
    !,
    setting(max_examples, Max),
    length(Files0, Count),
    (   Count > Max
    ->  length(Files, Max),
        append(Files, _, Files0)
    ;   Files = Files0
    ),
    format('~nExamples (verified by running them):~n'),
    forall(member(File-_How, Files),
           example(File)).
examples(_).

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

example(File) :-
    example_path(File, Path),
    read_file_to_string(Path, Content, [encoding(utf8)]),
    format('~n----- example ~w.md -----~n~n', [File]),
    format('~s', [Content]),
    (   string_concat(_, "\n", Content)
    ->  true
    ;   nl
    ).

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
    setting(mcp_url, MCP),
    public_url(Request, '/api/help', [object('append/3')], HelpEx),
    public_url(Request, '/api/help', [object(append)], HelpEx2),
    public_url(Request, '/api/help', [section(tabling)], SecEx),
    public_url(Request, '/api/apropos', [q('read json')], AproposEx),
    format('# SWI-Prolog~n~n'),
    format('> SWI-Prolog is a free, comprehensive implementation of the \c
            Prolog language, ISO compliant and extended with modules, \c
            tabling, constraints, threads, strings and dicts, and an \c
            extensive library.  This documentation is for version \c
            ~d.~d.~d.~n~n', [Major, Minor, Patch]),
    format('The documentation is available as plain text, the same text \c
            that `help/1` shows in the Prolog toplevel.  Predicate \c
            documentation includes the line that loads the library and \c
            verified examples.~n~n'),
    format('## Documentation services~n~n'),
    format('- [Help for a predicate](~w): use `object=Name/Arity`, \c
            `Name//Arity` for a DCG non-terminal, `Name` for all \c
            predicates with that name, `f(Name/Arity)` for an arithmetic \c
            function or `c(Name)` for a C API function.  \c
            Example: <~w>~n', [HelpEx, HelpEx2]),
    format('- [Manual section](~w): use `section=Label`.  The text lists \c
            the subsections.~n', [SecEx]),
    format('- [Search](~w): searches the names and summaries of the \c
            documentation.  Parameters: `q`, `limit` (default 20), \c
            `offset`, and `type` (one of `predicate`, `function`, \c
            `section`, `c_function`).~n', [AproposEx]),
    format('- MCP server: ~w gives the same documentation to MCP clients, \c
            together with tools to inspect source code.~n~n', [MCP]),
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
    format('~n## Packages~n~n'),
    format('Packages are part of the distribution, but documented \c
            separately.~n~n'),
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

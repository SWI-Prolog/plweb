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


:- module(ex_colour,
          [ colour_code_blocks/4        % +File, +PIs, +DOM0, -DOM
          ]).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(sgml)).
:- use_module(library(prolog_xref)).
:- use_module(library(pldoc/doc_colour)).
:- use_module(library(pldoc/doc_htmlsrc)).

/** <module> Colour the code of examples

The Prolog code blocks of an example are coloured with the PlDoc source
to HTML translation.  All Prolog blocks of an example are colourised as
one source, so a query can refer to the predicates of an earlier program
block.  Goals link to their definition in the example or to the manual.

The answers in query blocks are not Prolog.  They are replaced by white
space for colouring and appear in a `span` of class `answer`.
*/

:- multifile
    prolog:xref_source_identifier/2,
    prolog:xref_open_source/2.

:- thread_local
    ex_text/3.                          % Id, Kind, Text

prolog:xref_source_identifier(ex_src(Id, Kind), ex_src(Id, Kind)).
prolog:xref_open_source(ex_src(Id, Kind), Stream) :-
    ex_text(Id, Kind, Text),
    open_string(Text, Stream).

%!  colour_code_blocks(+File, +PIs, +DOM0, -DOM) is det.
%
%   Replace the Prolog code blocks in the  DOM of the example File by
%   coloured  HTML.  Calls  to  the  predicates  in  PIs  (a  list  of
%   Name/Arity) are wrapped in a `span` of class `ex-self`.  If
%   colouring fails, DOM is DOM0.

colour_code_blocks(File, PIs, DOM0, DOM) :-
    findall(Code, prolog_block(DOM0, Code), Blocks),
    Blocks \== [],
    catch(colour_blocks(File, PIs, Blocks, Coloured), E,
          ( print_message(warning, E), fail )),
    !,
    replace_blocks(DOM0, DOM, Coloured, []).
colour_code_blocks(_, _, DOM, DOM).

prolog_block(DOM, Code) :-
    sub_term(pre(Attrs, Code), DOM),
    prolog_attrs(Attrs),
    text(Code).

text(Code) :-
    (   atom(Code)
    ;   string(Code)
    ),
    !.

prolog_attrs(Attrs) :-
    is_list(Attrs),
    memberchk(ext(Ext), Attrs),
    !,
    prolog_ext(Ext).
prolog_attrs(_).

prolog_ext('').
prolog_ext(prolog).
prolog_ext(wrong).

%   replace_blocks(+DOM0, -DOM, +Coloured, -Rest)
%
%   Replace the Prolog blocks of DOM0, in order, by Coloured.

replace_blocks(pre(Attrs, Code), pre(Attrs1, Content), [Content|T], T) :-
    prolog_attrs(Attrs),
    text(Code),
    !,
    add_class(Attrs, 'ex-src', Attrs1).
replace_blocks(List0, List, C0, C) :-
    is_list(List0),
    !,
    foldl(replace_blocks, List0, List, C0, C).
replace_blocks(T0, T, C0, C) :-
    compound(T0),
    !,
    compound_name_arguments(T0, Name, Args0),
    foldl(replace_blocks, Args0, Args, C0, C),
    compound_name_arguments(T, Name, Args).
replace_blocks(T, T, C, C).

add_class(Attrs0, Class, Attrs) :-
    is_list(Attrs0),
    select(class(C0), Attrs0, Attrs1),
    !,
    Attrs = [class([C0,Class])|Attrs1].
add_class(Attrs0, Class, [class(Class)|Attrs]) :-
    (   is_list(Attrs0)
    ->  Attrs = Attrs0
    ;   Attrs = [Attrs0]
    ).

%!  colour_blocks(+File, +PIs, +Blocks, -Coloured) is semidet.
%
%   Coloured is a list holding the HTML content of the `pre` element
%   for each code block in Blocks.

colour_blocks(File, PIs, Blocks0, Coloured) :-
    maplist(text_to_string, Blocks0, Blocks),
    flag(ex_colour, N, N+1),
    Id = N,
    foldl(block_text, Blocks, Ranges, 0, _),
    atomic_list_concat(Blocks, '\n', Text0),
    string_concat(Text0, "\n", Text),
    maplist(block_code, Blocks, Codes),
    atomic_list_concat(Codes, '\n', Code0),
    string_concat(Code0, "\n", Code),
    format(atom(Prefix), 'ex:~w:', [File]),
    setup_call_cleanup(
        ( asserta(ex_text(Id, text, Text)),
          asserta(ex_text(Id, code, Code))
        ),
        ( colour_fragments(ex_src(Id, code), Fragments0),
          answer_fragments(Text, Code, Answers),
          append(Fragments0, Answers, Fragments1),
          sort(1, @=<, Fragments1, Fragments2),
          maplist(top_fragment(Code), Fragments2, Fragments3),
          maplist(self_fragment(PIs), Fragments3, Fragments),
          maplist(block_html(ex_src(Id, text), Fragments, Prefix),
                  Ranges, Coloured)
        ),
        ( retractall(ex_text(Id, _, _)),
          xref_clean(ex_src(Id, code))
        )).

block_text(Block, Start-End, Start, Next) :-
    string_length(Block, Len),
    End is Start+Len,
    Next is End+1.

block_html(Src, Fragments, Prefix, Range, Content) :-
    with_output_to(
        string(HTML),
        source_to_html(Src, stream(current_output),
                       [ header(false),
                         title(example),
                         line_numbers(false),
                         format_comments(false),
                         fragments(Fragments),
                         range(Range),
                         id_prefix(Prefix)
                       ])),
    load_html(string(HTML), DOM, [space(preserve)]),
    DOM = [element(pre, _, Content)].

%!  block_code(+Block, -Code) is det.
%
%   Code is Block with all text that is not Prolog replaced by white
%   space.  In a block with queries, these are the answers: the lines
%   after the line that ends the query, up to the next query.  See
%   tools/check_examples.pl in the examples repository.

block_code(Block, Code) :-
    split_string(Block, "\n", "", Lines0),
    (   member(L, Lines0),
        string_concat("?-", _, L)
    ->  query_lines(Lines0, out, Lines)
    ;   Lines = Lines0
    ),
    atomic_list_concat(Lines, '\n', Code).

query_lines([], _, []).
query_lines([H|T0], State0, [L|T]) :-
    (   string_concat("?-", _, H)
    ->  State1 = in
    ;   State1 = State0
    ),
    (   State1 == in
    ->  L = H,
        (   query_end(H)
        ->  State = out
        ;   State = in
        )
    ;   blank(H, L),
        State = out
    ),
    query_lines(T0, State, T).

query_end(Line) :-
    split_string(Line, "", " \t", [L0]),
    (   sub_string(L0, B, _, _, "%")
    ->  sub_string(L0, 0, B, _, L1),
        split_string(L1, "", " \t", [L])
    ;   L = L0
    ),
    string_concat(_, ".", L).

blank(Line, Blank) :-
    string_length(Line, Len),
    length(Spaces, Len),
    maplist(=(0' ), Spaces),
    string_codes(Blank, Spaces).

%!  answer_fragments(+Text, +Code, -Fragments) is det.
%
%   Fragments are fragment(Start, End, answer, []) terms for the lines
%   that hold text in Text and are blank in Code.

answer_fragments(Text, Code, Fragments) :-
    split_string(Text, "\n", "", TLines),
    split_string(Code, "\n", "", CLines),
    foldl(answer_line, TLines, CLines, Fragments0, 0, _),
    exclude(==(none), Fragments0, Fragments).

answer_line(TLine, CLine, Fragment, Start, Next) :-
    string_length(TLine, Len),
    Next is Start+Len+1,
    (   TLine \== CLine,
        split_string(TLine, "", " \t", [Content]),
        Content \== ""
    ->  End is Start+Len,
        Fragment = fragment(Start, End, answer, [])
    ;   Fragment = none
    ).

%   top_fragment(+Code, +Fragment0, -Fragment)
%
%   PlDoc renders a directive as a block element and omits the newline
%   after it.  We render queries and directives as normal text, using
%   the classes `query` and `decl`.

top_fragment(Code, fragment(S,E,directive,Sub), fragment(S,E,Class,Sub)) :-
    !,
    (   sub_string(Code, S, 2, _, "?-")
    ->  Class = query
    ;   Class = decl
    ).
top_fragment(_, Fragment, Fragment).

%   self_fragment(+PIs, +Fragment0, -Fragment)
%
%   Wrap the name of calls to PIs in a fragment of class `ex-self`.

self_fragment(PIs, fragment(S,E,C,Sub0), Fragment) :-
    maplist(self_fragment(PIs), Sub0, Sub),
    (   C = goal(_, Goal),
        self_goal(Goal, PIs)
    ->  Fragment = fragment(S,E,'ex-self',[fragment(S,E,C,Sub)])
    ;   Fragment = fragment(S,E,C,Sub)
    ).

self_goal(Goal, PIs) :-
    callable(Goal),
    functor(Goal, Name, Arity, _),
    (   memberchk(Name/Arity, PIs)
    ->  true
    ;   Name == (>>)                    % yall lambda
    ->  memberchk((>>)/_, PIs)
    ).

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
          [ colour_example/4            % +File, +PIs, +DOM0, -DOM
          ]).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(pldoc/doc_htmlsrc)).
:- use_module(source_messages).

/** <module> Colour the code of examples

The Prolog code blocks of an example are coloured by
colour_code_blocks/3 from PlDoc.  All Prolog blocks of an example are
coloured as one source, so a query can refer to the predicates of an
earlier program block.  Goals link to their definition in the example
or to the manual.
*/

%!  colour_example(+File, +PIs, +DOM0, -DOM) is det.
%
%   Replace the Prolog code blocks in the  DOM of the example File by
%   coloured  HTML.  Calls  to  the  predicates  in  PIs  (a  list  of
%   Name/Arity) are wrapped in a `span` of class `ex-self`.  If
%   colouring fails, DOM is DOM0.  Messages are written to the log file
%   for source code (see log_source_messages/1).

colour_example(File, PIs, DOM0, DOM) :-
    findall(Code, prolog_block(DOM0, Code), Blocks),
    Blocks \== [],
    format(atom(Prefix), 'ex:~w:', [File]),
    log_source_messages(
        catch(colour_code_blocks(Blocks, Coloured,
                                 [ classify(false),
                                   highlight(PIs),
                                   highlight_class('ex-self'),
                                   id_prefix(Prefix)
                                 ]), E,
              ( print_message(warning, E), fail ))),
    !,
    replace_blocks(DOM0, DOM, Coloured, []).
colour_example(_, _, DOM, DOM).

%   prolog_block(+DOM, -Code) is nondet.
%
%   Code is the text of a Prolog code block: a block without a
%   language or with `prolog` or `wrong` (see the README of the
%   examples).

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
    add_class(Attrs, 'prolog-src', Attrs1).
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

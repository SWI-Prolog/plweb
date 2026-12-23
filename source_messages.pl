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

:- module(source_messages,
          [ log_source_messages/1       % :Goal
          ]).

/** <module> Log messages from processing source code

Cross-referencing and colouring source  code   prints  warnings and errors
about this code, e.g., missing files or  syntax   errors  in a pack.  These
messages are not about the server.   They are written to
`source-warnings.log` in the log directory instead of `user_error`, such
that they do not hide the messages about the server.

@see update_pack_metadata/0, which writes `pack-warnings.log`.
*/

:- meta_predicate
    log_source_messages(0).

:- multifile
    user:message_hook/3,
    user:thread_message_hook/3.
:- dynamic
    user:message_hook/3.
:- thread_local
    user:thread_message_hook/3.

%!  log_source_messages(:Goal) is semidet.
%
%   Run once(Goal), writing the warnings and errors  it prints to the log
%   file for source code messages.  Exceptions are not affected.

log_source_messages(Goal) :-
    setup_call_cleanup(
        asserta((user:thread_message_hook(_Term, Kind, Lines) :-
                     source_messages:log_message(Kind, Lines)), Ref),
        once(Goal),
        erase(Ref)).

%   Failure to colour a term is always about  the source.  This concerns all
%   pages that show source code, including those served by PlDoc.

user:message_hook(format(Format, _), Kind, Lines) :-
    source_messages:colour_message(Format),
    source_messages:log_message(Kind, Lines).

colour_message(Format) :-
    atomic(Format),
    sub_atom(Format, 0, _, _, 'Failed to colourise').

%   log_message(+Kind, +Lines) is semidet.
%
%   Write the message to the log file.   Fails for other messages than
%   warnings and errors and if we cannot write the log file, such that the
%   message is printed normally.

log_message(Kind, Lines) :-
    log_kind(Kind),
    catch(with_mutex(source_messages, write_message(Kind, Lines)), _, fail).

log_kind(warning).
log_kind(error).

write_message(Kind, Lines) :-
    absolute_file_name(log('source-warnings.log'), File),
    rotate(File),
    setup_call_cleanup(
        open(File, append, Out, [encoding(utf8)]),
        print_message_lines(Out, kind(Kind), Lines),
        close(Out)).

%   rotate(+File) is det.
%
%   Keep one old log file if File gets too big.

max_log_size(10 000 000).

rotate(File) :-
    exists_file(File),
    size_file(File, Size),
    max_log_size(Max),
    Size > Max,
    !,
    atom_concat(File, '.old', Old),
    rename_file(File, Old).
rotate(_).

/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@cs.vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (C): 2020, VU University Amsterdam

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

:- module(http_watchdog, []).
:- use_module(library(http/http_exception), []).
:- autoload(library(broadcast), [broadcast/1]).
:- autoload(library(aggregate), [aggregate_all/3]).

:- multifile http:map_exception_to_http_status_hook/4.

http:map_exception_to_http_status_hook(E, _, _, _) :-
    E = error(resource_error(Which),_),
    \+ request_resource(Which),
    outof(Which, E),
    fail.

%!  request_resource(+Resource) is semidet.
%
%   True when running out of Resource only affects the current request.
%   A stack overflow is reported as a 503 reply and the memory is
%   reclaimed.  The others are limits that are exceeded by the request
%   itself.  There is no reason to restart the server and counting them
%   allows a client to stop the server.

request_resource(Which) :-
    atom(Which),
    request_resource_(Which).

request_resource_(stack).
request_resource_(max_request_size).
request_resource_(max_line_length).
request_resource_(max_header_size).

:- dynamic
    out_of/2.                           % Resource, Time

%!  outof(+Resource, +Error) is det.
%
%   Register that we ran out of Resource.  Stops the server if this
%   happens for the 5th time within an hour, printing the last Error.

outof(Which, Error) :-
    get_time(Now),
    Del is Now - 3600,
    forall(( out_of(Which, Then),
             Then < Del
           ),
           retractall(out_of(Which, Then))),
    aggregate_all(count, out_of(Which, _), Count),
    Count > 3,
    !,
    print_message(error, Error),
    print_message(error, http_watchdog(Which)),
    broadcast(http(watchdog(Which))),
    halt(1).
outof(Which, _Error) :-
    get_time(Now),
    asserta(out_of(Which, Now)).

:- multifile prolog:message//1.

prolog:message(http_watchdog(Which)) -->
    [ 'Watchdog: stopping the server: 5 times out of ~p within an hour'-[Which] ].


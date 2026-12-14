/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (C): 2020-2925, SWI-Prolog Solutions b.v.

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

:- module(fastly,
          [ purge_location/1,           % +Location
            purge_all/0
          ]).
:- use_module(library(json)).
:- use_module(library(http/http_open)).
:- use_module(library(http/http_path)).
:- use_module(library(settings)).
:- use_module(library(error)).

:- use_module(parms).

/** <module> Purge pages on our CDN

purge_location/1 purges a single URL and needs no credentials.
purge_all/0 purges the entire cache of the service and uses the Fastly
API.  This requires the settings `fastly:service_id` and
`fastly:api_key` in `data/private/plweb.conf`, e.g.

    setting(fastly:service_id, '<service id>').
    setting(fastly:api_key, '<API token>').

The API token needs the `purge_all` scope.  The server loads
`plweb.conf` at startup.  If the settings are not set, e.g., because
this file is loaded on its own, purge_all/0 loads `plweb.conf`.
*/

:- setting(service_id, atom, '',
           "Fastly service id of www.swi-prolog.org").
:- setting(api_key, atom, '',
           "Fastly API token with purge_all scope").

:- multifile
    http_open:map_method/2.

http_open:map_method(purge, 'PURGE').

%!  purge_location(+Location) is det.
%
%   Send a purge request for a Fastly URL

purge_location(Location) :-
    compound(Location),
    !,
    http_absolute_location(Location, Path, []),
    purge_location(Path).
purge_location(Location) :-
    server(cdn, Server),
    format(string(URL), 'https://~w~w', [Server, Location]),
    setup_call_cleanup(
        http_open(URL, In,
                  [ method(purge)
                  ]),
        json_read_dict(In, Reply),
        close(In)),
    (   Reply.get(status) == "ok"
    ->  true
    ;   print_message(warning, fastly(purge(Reply)))
    ).

%!  purge_all is det.
%
%   Purge all content of our Fastly service.  This is needed after
%   changes that affect many pages, such as the site skin or HTTP
%   headers.
%
%   @error existence_error(setting, Name) if the service id or API key
%   is not configured.

purge_all :-
    fastly_setting(service_id, Service),
    fastly_setting(api_key, Key),
    format(string(URL), 'https://api.fastly.com/service/~w/purge_all',
           [Service]),
    setup_call_cleanup(
        http_open(URL, In,
                  [ post(atom('')),
                    request_header('Fastly-Key'=Key),
                    request_header('Accept'='application/json'),
                    status_code(Code)
                  ]),
        json_read_dict(In, Reply),
        close(In)),
    (   Code == 200,
        Reply.get(status) == "ok"
    ->  print_message(informational, fastly(purged_all))
    ;   print_message(error, fastly(purge_all(Code, Reply))),
        fail
    ).

fastly_setting(Name, Value) :-
    setting(Name, Value0),
    Value0 \== '',
    !,
    Value = Value0.
fastly_setting(Name, Value) :-
    load_settings(private('plweb.conf')),
    setting(Name, Value),
    (   Value == ''
    ->  existence_error(setting, fastly:Name)
    ;   true
    ).

:- multifile
    prolog:message//1.

prolog:message(fastly(purged_all)) -->
    [ 'Fastly: purged all content' ].
prolog:message(fastly(purge_all(Code, Reply))) -->
    [ 'Fastly: purge_all failed (status ~w): ~p'-[Code, Reply] ].

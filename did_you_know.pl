/*  Part of SWI-Prolog

    Author:        Anne Ogborn
    WWW:           https://www.swi-prolog.org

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

:-module(did_you_know,
	 [ did_you_know_script//1,
	   did_you_know//0
	 ]).

/**  <module>  Interesting snippets about SWI-Prolog

This module generates the 'Did You Know   blah blah' bit that appears on
every pldoc and SWI-Prolog website page.
*/

:- use_module(library(http/html_write)).
:- use_module(library(http/http_dispatch)).
:- use_module(library(random)).
:- use_module(library(debug)).
:- use_module(news).
:- use_module(holidays).
:- use_module(page).
:- use_module(library(http/js_write)).

:- http_handler(root(dyk), did_you_know, []).

%%	did_you_know(+Request)
%
%	Reply with a non-cacheable DYK fragment.

did_you_know(_Request) :-
	disable_client_cache,
	reply_html_page(plain,
			title('SWI-Prolog Did You Know'),
			\did_you_know).

disable_client_cache :-
	format('Cache-Control: private, no-store\r\n').

%%	did_you_know_script(+Id)//
%
%	Emit script to fetch DYK through AJAX

did_you_know_script(Id) -->
	html('Did you know ... '),
	{ http_link_to_id(did_you_know, [], HREF) },
	js_script({|javascript(Id, HREF)||
		   $(function() {
		     $.ajax({ url: HREF,
			      success: function(data) {
					   console.log(data);
			        $("#"+Id).html(data);
			      }
		            });
		   });
		  |}).


%%	did_you_know//
%
%	Generate a DYK fragment.

did_you_know -->
	{ maybe(0.2) },
	!,
	html([ span(class('dyk-sponsor'), 'We need you to '),
	       \github_actions([sponsor]),
	       span(class('dyk-sponsor'), ' to keep SWI-Prolog sustainable')
	     ]).
did_you_know -->
	{ maybe(0.5) },
	random_news, !.
did_you_know -->
	{ todays_holiday(april_fools_day),
	  maybe(0.1)
	},
	random_silly_hint.
did_you_know -->
	random_hint.

random_silly_hint -->
	{ predicate_property(afdyk(_,_), number_of_clauses(N)),
	  (   debugging(dyk(Id)),
	      integer(Id)
	  ->  true
	  ;   random_between(1, N, Id)
	  ),
	  afdyk(Id, Saying)
	},
	say_af_saying(Saying).

say_af_saying(Text-Link) -->
	{ link(Link, HREF) },
	html([ span(class(lbl), 'Did you know?'),
	       ' ',
	       span(id(dyknow), a(href(HREF), Text))
	     ]).
say_af_saying(news(Text-Link)) -->
	{ link(Link, HREF) },
	html([ span(class(lbl), 'News:'),
	       ' ',
	       span(id(dyknow), a(href(HREF), Text))
	     ]).
say_af_saying(news(Text)) -->
	html([ span(class(lbl), 'News:'),
	       ' ',
	       span(id(dyknow), Text)
	     ]).
say_af_saying(Text) -->
	html([ span(class(lbl), 'Did you know?'),
	       ' ',
	       span(id(dyknow), Text)
	     ]).

random_hint -->
	{ predicate_property(dyk(_,_), number_of_clauses(N)),
	  (   debugging(dyk(Id)),
	      integer(Id)
	  ->  true
	  ;   random_between(1, N, Id)
	  ),
	  dyk(Id, Saying),
	  (   Saying = (Text-Link)
	  ->  link(Link, HREF),
	      Info = a(href(HREF), Text)
	  ;   Info = Saying
	  )
	},
	html([ span(class(lbl), 'Did you know?'),
	       ' ',
	       span(id(dyknow), Info)
	     ]).

link(section(Id), HREF) :- !,
	http_link_to_id(pldoc_man, [section=Id], HREF).
link(object(Obj), HREF) :-
	format(string(SObj), '~w', Obj),
	http_link_to_id(pldoc_doc_for, [object=SObj], HREF).
link(package(Name), HREF) :- !,
	format(atom(HREF), '/pldoc/package/~w', [Name]).
link(pack(Name), HREF) :- !,
	http_link_to_id(pack_list, [p(Name)], HREF).
link(library(Name), HREF) :- !,
	format(atom(HREF), '/pldoc/doc/_SWI_/library/~w.pl', [Name]).
link(HREF, HREF).


%%	dyk(Id, Saying) is nondet
%
%	True if Saying is a DYK exression.  They come in two forms:
%
%	  * HTML - HREF
%	  * HTML
%
%	be careful with line lengths for sayings, 40 chars max
:- multifile  term_expansion/2.

:- nb_setval(dyk_id, 1).
term_expansion(dyk(Saying), dyk(Id, Saying)) :-
	nb_getval(dyk_id, Id),
	Id2 is Id+1,
	nb_setval(dyk_id, Id2).

dyk(['SWI-Prolog is ', Years, ' years old']) :-
	get_time(Now),
	Years is floor((Now-536454000)/(365*24*3600)).
dyk(['the ', b('Profiler'), ' can speed up your code']-section(profile)).
dyk('You can hot-swap code'-library(hotfix)).
dyk('M-/ does autocomplete in pceEmacs').
dyk('C-c C-c CamelCasesWords in pceEmacs').
dyk('C-c C-- underscores_words_in_pce_emacs').
dyk('C-+ and C-- changes font size in pceEmacs').
dyk('Quasi Quoting allows embedding e.g. html, javascript, etc.'-section('quasiquotations')).
dyk('You can configure your environment'-section('initfile')).
dyk(['SWI-Prolog supports the ', b('Snowball'), ' stemmer']-section('snowball')).
dyk(['SWI-Prolog supports ', b(tabling), ' (SLG resolution)']-section('tabling')).
dyk('SWI-Prolog has an RDF Semantic Web Server'-'http://cliopatria.swi-prolog.org/home').
dyk('You can interface C++ to SWI-Prolog'-package('pl2cpp')).
dyk('SWI-Prolog can work with many archive files'-package('archive')).
dyk('This website is written entirely in SWI-Prolog'-package('http')).
dyk(['about the full featured ', b('web framework')]-package('http')).
dyk(['SWI-Prolog can act as an ', b('http client')]-section('http-clients')).
dyk('SWI-Prolog supports PDT, the Prolog Development Tools').
dyk('You can get Javadoc style documentation automatically'-package('pldoc')).
dyk(['SWI-Prolog has a ', b('unit test framework')]-package('plunit')).
dyk(['SWI-Prolog has a ', b('Natural Language Processing (NLP)'), ' library']-package('nlp')).
dyk(['SWI-Prolog supports ', b('Google Protocol Buffers')]-package('protobufs')).
dyk('SWI-Prolog talks to R'-pack(real)).
dyk(['SWI-Prolog has ', b('powerful Semantic Web tools')]-package('semweb')).
dyk(['SWI-Prolog can ', b('parse HTML/SGML/XML')]-package('sgml')).
dyk(['SWI-Prolog has extensive ', b('GIS Support')]).
dyk(['SWI-Prolog has support for ', b('large, static tables')]-package('table')).
dyk(['SWI-Prolog supports ', b('TIPC')]-package('tipc')).
dyk(['You can read/write ', b('.zip'), ' files']-package('zlib')).
dyk(['SWI-Prolog can talk to many other languages']-'/contrib/').
dyk(['You can control ', b('MIDI'), ' on Mac with SWI-Prolog']-'/contrib/SamerAbdallah/index.html').
dyk(['SWI-Prolog has ', b('an OpenGL Interface')]-'/contrib/OpenGL.html').
dyk(['SWI-Prolog is highly ', b('cross platform')]-'/build/').
dyk('SWI-Prolog has multiple high quality random number generators'-'/contrib/SamerAbdallah/index.html').
dyk('The SWI-Prolog manual is available in printed form'-
    'http://books.google.nl/books/about/SWI_Prolog_Reference_Manual_6_2_2.html?id=q6R3Q3B-VC4C&redir_esc=y').
dyk(['ETALIS ', b('Event Processing'), ' runs on SWI-Prolog']-'http://code.google.com/p/etalis/').
dyk('This website\'s code is available'-'https://github.com/SWI-Prolog/plweb').
dyk(['SWI-Prolog can talk to ', b('Matlab')]-'/contrib/SamerAbdallah/index.html').
dyk(['SWI-Prolog has an active ', b('Discourse forum')]-'https://swi-prolog.discourse.group/').
dyk(['Jan loves it when you ', b('Report Bugs')]-'https://github.com/SWI-Prolog/issues/issues').
dyk(['You can get ', span(class=colored, 'COLORED'), ' text on the command line']-'/FAQ/ColorConsole.html').
dyk(['SWI-Prolog has a ', b('Nifty IDE')]-'/IDE.html').
dyk(['SWI-Prolog has a ', b('Graphic Debugger')]-'/gtrace.html').
dyk(['Try C-c C-n in pceEmacs']-'/navigator.html').
dyk('Try gxref. from the top level with a large project open'-'/gxref.html').
dyk('Your proprietary application can use SWI-Prolog'-'/license.html').
dyk(['SWI-Prolog has an interface to FANN, a foss ', b('Neural Net'), ' library']-'http://leenissen.dk/fann/wp/').
dyk('SWI-Prolog has lots of useful Packages'-'/pack/list').
dyk(['SWI-Prolog can ', b('track open source licenses')]-section(softlicense)).
dyk(['SWI-Prolog has a pack to access ', b('Pubmed Data')]-pack(pubmed)).
dyk(['SWI-Prolog has ', b('Multi-Thread support')]-section(threads)).
dyk(['SWI-Prolog provides ', b('general DCG primitives')]-library('dcg/basics')).
dyk('SWI-Prolog can handle Unix signals'-section(signal)).
dyk('SWI-Prolog can lazily parse a file'-section(pureinput)).
dyk('You can add menus to the swipl-win console'-section('epilog-api')).
dyk(['SWI-Prolog has a ', b('Profiler')]-section(profile)).
dyk('SWI-Prolog supports DDE on Windows'-section('DDE')).
dyk(['You can create ', b('stand alone exe files'), ' from SWI-Prolog code']-section(runtime)).
dyk('SWI-Prolog supports arbitrarily large integers').
dyk('SWI-Prolog supports rational numbers (\u211A)').
% below here added by AO 2015-01-18
dyk(['There\'s an API to interact with ', b('Amazon')]-pack(amazon_api)).
dyk('Nifty call graphs'-pack(callgraph)).
dyk('condition is an alternative to exceptions'-pack(condition)).
dyk('You can train markov chains with BIMS'-pack(bims)).
dyk('anything in single quotes is an atom').
dyk('Logtalk is now a pack'-pack(logtalk)).
dyk('SWI-Prolog has probabilistic logic'-pack(cplint)).
dyk(['DCG help at lib ',
     a(href='/pldoc/doc/swi/library/dcg/basics.pl', 'dcg/basics'),
     ' & packs dcg_util & dcg_utils']).
dyk('automatic UML->Prolog translation'-pack(dia)).
dyk('docstore is a document oriented DB in SWI-Prolog'-pack(docstore)).
dyk('you can deploy to dotcloud'-pack(dotcloud)).
dyk('CQL makes dealing with SQL easier'-section('/packages/cql.html')).
dyk('you can turn ugraphs into graphml'-pack(graphml)).
dyk('you can turn terms into graphviz (.dot) files'-pack(gvterm)).
dyk('about nifty JoCaml style multithreading'-pack(jolog)).
dyk('the first Prolog interpreter was in Algol-W by Philippe Roussel (1972)').
dyk('julian pack offers match based dates'-pack(julian)).
dyk('you can parse markdown'-pack(markdown)).
dyk('don\'t use format/2 to print debug messages'-section(debug)).
dyk('don\'t use format/2 to print errors'-object(print_message/2)).
dyk('there\'s a simplex library'-section(simplex)).
dyk('use mavis for type checking'-pack(mavis)).
dyk('you can read ODF spreadsheets'-pack(odf_sheet)).
dyk('how to submit a patch'-'/howto/SubmitPatch.html').
dyk('add language:prolog in github search').
dyk('there is an official Docker library for SWI-Prolog'-'/Docker.html').
dyk('there is a Docker image SWISH'-'/Docker.html').
dyk('SWI-Prolog runs on Android Termux'-'/build/Termux.html').
dyk('SWI-Prolog can be compiled to WASM to run in your browser'-'https://wasm.swi-prolog.org/wasm/shell').
dyk('SWI-Prolog for WASM is an npm package'-'https://www.npmjs.com/package/swipl-wasm').
dyk(['Janus provides a rich and fast bi-directional interface to ', b('Python')]-package(janus)).
dyk(['Janus-swi lets you embed SWI-Prolog in ', b('Python')]-'https://pypi.org/project/janus-swi/').
dyk('Sweep provides a rich Prolog mode for GNU-Emacs'-'https://eshelyaron.com/sweep.html').
dyk('SWI-Prolog supports the full Unicode character set \U0001F600'-section(widechars)).
dyk(['SWI-Prolog provides ', b(engines), ' for coroutinging']-section(engines)).
dyk('print_term/2 can print large terms in readable format'-object(print_term/2)).
dyk([i('Blobs'), ' provide access to typed and garbage collected foreign data']-section(blob)).
dyk(['The ', b(libssh), ' pack provides secure login to Prolog server processes']-pack(libssh)).
dyk(['SWI-Prolog tabling provides ', i('Well Founded Semantics')]-section('WFS')).
dyk(['SWI-Prolog tabling provides ', i('incremental tabling')]-section('tabling-incremental')).
dyk(['SWI-Prolog tables can be ', i('shared'), ' between threads']-section('tabling-shared')).
dyk(['s(CASP) implements top-down answer set programming (ASP)']-pack('scasp')).
dyk(['s(CASP) add explanations to ASP']-pack('scasp')).
dyk(['s(CASP) implements ASP ', i('without grounding')]-pack('scasp')).
% below here added 2026-12-19: versions 9.3.17 ... 11.1.2
% Core
dyk(['SWI-Prolog has ', b('generational'), ' garbage collection']-
    '/pldoc/man?section=flags#flag:gc_generational').
dyk('Predicates created at runtime can be garbage collected'-
    '/pldoc/man?section=flags#flag:gc_code').
dyk('abolish_module/1 resets a module to an empty one'-object(abolish_module/1)).
dyk('Small predicates select clauses using a decision tree'-
    '/pldoc/man?section=flags#flag:head_selection').
dyk('jiti_list/1 shows the clause indexes of a predicate'-object(jiti_list/1)).
dyk('mode/1 declarations guide the clause indexing'-object((mode)/1)).
dyk('foldall/4 folds over all solutions of a goal'-object(foldall/4)).
dyk('term_minimal/2 gives a cyclic term its smallest form'-object(term_minimal/2)).
dyk('partial_compare/3 tells whether an order can still change'-
    object(partial_compare/3)).
dyk('push_prolog_flag/2 changes a flag temporarily'-object(push_prolog_flag/2)).
dyk('random_term/2 generates random terms for testing'-object(random_term/2)).
dyk('write_term/2 can truncate long text using max_text'-object(write_term/2)).
dyk(['#{name:"Bob"} is an ', b('anonymous dict')]-section(bidicts)).
dyk('Variables can be written as ?x'-'/pldoc/man?section=flags#flag:var_prefix').
dyk('X² and X₁ are valid variable names'-section(unicodesyntax)).
dyk('The libraries load fast from precompiled .qlf files'-section(qlf)).
dyk(['SWI-Prolog has ', b(apps), ', e.g., swipl pack list']-section('swipl-app')).
dyk(['Packs can add ', b(commands), ' to the toplevel']-section('pack-install')).
% Tabling
dyk(['auto_table/0 ', b('decides what to table'), ' for you']-object(auto_table/0)).
dyk('Tables can follow updates made by other threads'-
    section('tabling-incremental-threads')).
dyk('table_statistics/0 tells how your tables use memory'-
    object(table_statistics/0)).
% Development tools
dyk('The profiler can measure exact time and memory use'-object(profile/2)).
dyk('tdebug(http) debugs all HTTP worker threads'-object(tdebug/1)).
dyk('!! and !<num> repeat commands from the history'-section(history)).
dyk('Ctrl-Y in the console pastes text as a quoted atom').
dyk(['The ', b('swipl-win'), ' console runs on Windows, MacOS and Linux']-
    section('epilog-api')).
dyk('Ctrl-click a goal in the debugger to edit its source').
dyk('Messages link to the source in most terminals').
dyk('You can drop .pl files on the console to load them').
dyk('C-x 2 and C-x 3 split the editor and console windows').
dyk('C-x 8 RET inserts any Unicode symbol in PceEmacs').
dyk('PceEmacs speaks LSP to clangd to edit C and C++').
dyk('Tools/View memory shows where Prolog uses its memory').
dyk(['Try ', code('set_prolog_flag(theme, dark)')]-section(theme)).
dyk('The GUI follows the light or dark mode of your desktop'-section(theme)).
dyk('xpce runs natively on Windows, MacOS and Wayland').
dyk('xpce plays sound and video and reads gamepads').
dyk('xpce comes with the games Asteroids and Pong').
dyk('xpce can save any window as PDF or SVG').
% Unicode
dyk('unicode_name/2 finds characters by their name'-object(unicode_name/2)).
dyk('list_confusable_identifiers/0 finds look-alike names'-
    object(list_confusable_identifiers/0)).
dyk('atom_graphemes/2 splits text into visible characters'-
    object(atom_graphemes/2)).
% Libraries and packages
dyk('json_validate/3 checks JSON data against a schema'-object(json_validate/3)).
dyk('SWI-Prolog speaks JSON-RPC, as client and server'-package(json)).
dyk('sse_open/0 streams server-sent events'-object(sse_open/0)).
dyk('library(graphviz) computes graph layouts'-package(graphviz)).
dyk('SWI-Prolog supports post-quantum TLS key exchange'-object(ssl_context/3)).
% Platforms and website
dyk(['SWI-Tinker runs Prolog with a ', b(debugger), ' in your browser']-
    'https://wasm.swi-prolog.org/wasm/tinker').
dyk('JavaScript can run Prolog engines in your browser'-section('wasm-engines')).
dyk('SWI-Prolog runs on Windows for ARM64'-'/download/stable').
dyk('The MacOS version is a universal binary'-'/download/stable').
dyk('Manual pages show verified examples'-'/examples/').
dyk(['AI assistants can read these docs from ', b('llms.txt')]-'/llms.txt').
dyk('An MCP server gives AI assistants the manual'-'/llms.txt').
% Popular packs
dyk('lsp_server brings Prolog to VS Code and other editors'-pack(lsp_server)).
dyk('clpBNR solves constraints over the reals'-pack(clpBNR)).
dyk('prosqlite connects Prolog to SQLite'-pack(prosqlite)).
dyk('reif provides a pure if-then-else: if_/3'-pack(reif)).
dyk(['Aleph does ', b('Inductive Logic Programming')]-pack(aleph)).
dyk('func adds function application and composition'-pack(func)).
dyk('tap runs tests using the Test Anything Protocol'-pack(tap)).
dyk('quickcheck tests properties with random data'-pack(quickcheck)).
dyk('edcg extends DCGs with multiple accumulators'-pack(edcg)).
dyk('sldnfdraw draws SLDNF trees in LaTeX'-pack(sldnfdraw)).
dyk('openapi turns a Swagger spec into a server or client'-pack(openapi)).
dyk('ffi calls C functions without writing C'-pack(ffi)).
dyk('wordnet gives access to the WordNet database'-pack(wordnet)).
dyk(['TRILL does ', b('probabilistic'), ' description logic reasoning']-pack(trill)).

%%	afdyk(Id, Saying) is nondet
%
%	True if Saying is a DYK exression for april fools. They come in
%	four forms:
%
%	  * HTML - HREF
%	  * HTML
%	  * news(HTML - HREF)
%	  * news(HTML)
%
%	be careful with line lengths for sayings, 40 chars max

term_expansion(afdyk(Saying), afdyk(Id, Saying)) :-
	(   predicate_property(afdyk(_,_), number_of_clauses(N))
	->  Id is N+1
	;   Id = 1
	).

afdyk('SWI-Prolog complies with ISO JTC1/SC22/WG4'-'http://cobolstandard.info/wg4/wg4.html').
afdyk('C-c C-q automatically corrects syntax errors'-'/AprilFools.html').
afdyk('SWI-Prolog defaults to EBCDIC'-'/AprilFools.html').
afdyk(news('SWI-Prolog is now available on 9-track tape'-'/AprilFools.html')).
afdyk('pack_install(agi) installs Skynet'-'/AprilFools.html').
afdyk(['SWI-Prolog powers ', a(href='http://java.com' , 'this popular site')]).
afdyk('http_get is (?, ?, +)').
afdyk(news('A SWI-Prolog program beat the world champion in box hockey'-'/AprilFools.html')).
afdyk('8cD'-'https://github.com/Anniepoo/prolog-examples/blob/master/emoticons.pl').
afdyk(news('Bill Joy admits he\'s wrong, urges Prolog'-'/AprilFools.html')).
afdyk(['Prolog actually ', b('IS'), ' good for torturing undergrads']-'/AprilFools.html').
afdyk(news('Colmerauer admits Prolog isn\'t logical at all'-'/AprilFools.html')).
afdyk('about pack(antigravity)'-'/AprilFools.html').
afdyk('SWI-Prolog 7.1.29 requires OSGi and qPID'-'/AprilFools.html').
afdyk('this website powered by windmills'-'/dogfood.html').
afdyk('Nou breekt mijn klomp. Prolog is beter!'-'/AprilFools.html').
afdyk('about pack(klomp)'-'/AprilFools.html').
afdyk('about pack(cheese)'-'/AprilFools.html').
afdyk('about pack(chocolate)'-'/AprilFools.html').
afdyk('about pack(evil)'-pack(evil)).
afdyk('Use Appendix B for clear code'-section(hack)).
afdyk('Early Prologs ended clauses with AMEN'-
      'http://web.archive.org/web/20070703003934/www.lim.univ-mrs.fr/~colmer/ArchivesPublications/HistoireProlog/19november92.pdf').
afdyk('test'-pack(abdcsd)).



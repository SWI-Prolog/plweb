# Plan: strategy §3c on www.swi-prolog.org

Scope: what *this site* does for §3c. That is clean Markdown pages for each
predicate, `llms.txt`, version information, and examples. The `mcp` pack's
`prolog_help` server (live at ai.swi-prolog.org/mcp) already covers interactive
lookup. The plan below feeds it the same content rather than duplicating it.

## Status (2026-12-14): §1 and §2 implemented as plain text

Jan chose plain text over Markdown: it is what help/1 and the MCP server
already produce.  Not committed yet.

- swipl-devel `library(help)`: `help_text/3` (options for html_text/2).
  Defaults are `width(80)` and `text_align(left)`, with the
  "Availability:" line at the left margin.  `help_text/2` uses the same
  defaults, so the MCP server benefits too.
- plweb `llm_doc.pl`:
  - `/api/help?object=Spec`: Spec is `Name/Arity`, `Name//Arity`, `Name`,
    `f(Name/Arity)` or `c(Name)`; operators need no quotes (`=../2`).
    The response is the help_text, then the Markdown source of up to 3
    examples (setting `max_examples`), then the HTML URL.  An unknown
    object gives a 404 with suggestions: the same name with another arity,
    dwim_match/2, or apropos.
  - `/api/help?section=Label`: a manual section plus its subsections with
    URLs; `section=packages/json.html` gives a package document as a title
    plus its sections.
  - `/api/apropos?q=&type=&limit=&offset=`: ranked search with the library
    (`built-in` / `library(...)`) and a help URL per hit.
  - `/llms.txt`: the services, the manual chapters, the library sections
    and the packages.
  - Links use the setting `public_url` (default https://www.swi-prolog.org)
    rather than the request host, so they are safe to cache.
- plweb `page.pl`: documentation pages carry
  `<link rel="alternate" type="text/plain" href="/api/help?...">`.
- plweb `examples.pl`:
  - `example_files/2` and `example_path/2` are exported;
  - examples are skipped when rendering with `server(false)` (help_text), so
    the text gets the Markdown source instead;
  - `README.md` and `tools/` are no longer indexed as examples.
- mcp `prolog_help`:
  - `predicate_help`: optional arity, `dcg` flag, and suggestions when
    nothing is found;
  - `apropos` prints sections as "section N (anchor X)" instead of local
    file paths;
  - `manual_section` uses help_text/2;
  - 6 new tests.

- Examples (later the same day):
  - `/api/examples?object=Spec[&limit=N]` returns the examples only, best
    first; each is marked "about", "uses" or "mentions" the object.
  - `/api/help` has `examples=best|none|all`.  `best` (the default)
    includes only the examples about the object and adds a line
    "N more examples: URL".
  - MCP has a `predicate_examples` tool that fetches from `/api/examples`
    (setting `mcp_server_prolog_help:examples_url`).

Still open:
- pldoc's `object_changelog` (cmake -DCHANGELOG=ON) may already provide
  "Since:" (§3); check whether the site can use it.
- Doc rendering glitches seen in the text:
  - the LaTeX backquote in format/2 shows as ‘;
  - `''` in json_read_dict/3 shows as ”.
- apropos ranks the chapter "tabling" below its subsections.

## 0. Decisions needed first

1. **Licence for plweb-examples: decided, 0BSD** (LICENSE committed on
   master of the examples repo, not yet pushed).  Earlier text:  The
   repo has no licence file.  Examples
   are meant to be pasted into other people's code, so the licence should
   not require attribution: 0BSD (OSI-approved, short) or CC0.  BSD-2
   would oblige everyone who copies a 5-line snippet to keep a notice.
   Add a LICENSE file and a line in README.md saying that contributions
   are accepted under the same licence.  For mined examples, the rule is
   "learn the pattern, write new code".  The pipeline checks this with a
   verbatim-overlap test against the corpus: an example line of 35
   characters or more that occurs in the corpus is flagged.  In the
   pilot only generic lines matched (a `use_module` directive, a
   predicate head, the documented call templates).  Annotations from
   `post.db` are treated as inspiration in the same way, not copied.
2. **Where the Markdown renderer lives.**  Recommended: in swipl itself
   (`library(help)` or a new `library(pldoc/doc_markdown)`), not in plweb.
   The site, the MCP `predicate_help` tool and `help/1` then produce the
   same text.  plweb only serves it.
3. **The exact semantics of an example file**, so one checker can verify all
   of them (see 4a).  The pilot found that three independently written
   checkers disagree on this.

## 1. Markdown page for each predicate

**Content** (one page per predicate indicator):

```
# append/3
Load: :- use_module(library(lists)).        % or "built-in"
Since: 5.x.y   [Deprecated: use X instead]
Modes:
    append(?List1, ?List2, ?List1AndList2) is nondet
<description, as Markdown>
Errors: ...
See also: append/2, ...
## Examples
<verified examples from plweb-examples>
HTML: https://www.swi-prolog.org/pldoc/doc_for?object=append/3
```

The `Load:` line matters as much as anything else on the page.  Models
regularly forget the `use_module` or guess the wrong library.

**Sources**:

- Library predicates: the PlDoc comment, which is already Markdown-like
  (`doc_comment/4`).  Render the mode lines, then the wiki text close to
  verbatim.
- Built-ins and package manuals: the HTML generated from LaTeX, through a
  DOM→Markdown converter.  `help_text/2` currently converts it to *plain*
  text with `html_text/2`.  Markdown keeps code blocks, `var` and links.

**Site work** (plweb):

- New handler, e.g. `/pldoc/man.md?predicate=append/3` and
  `/pldoc/man.md?section=ID`.  Also answer `Accept: text/markdown` on the
  existing `doc_for`/`man` URLs.  Prefer a distinct URL as the canonical
  one, because content negotiation needs `Vary: Accept` on Fastly, which
  splits the cache.
- Add `<link rel="alternate" type="text/markdown" href=...>` to the HTML
  predicate pages (a hook in `page.pl`).
- Ambiguous names (same name/arity in several libraries) give one page
  listing every definition, each with its own `Load:` line.
- Plain `text/markdown; charset=UTF-8`, no site chrome, cacheable.

## 2. `llms.txt`

`/llms.txt`, following llmstxt.org, served by a handler like the one in
`well_known.pl`:

- H1, then a two-line summary: what SWI-Prolog is, its version, and "use the
  MCP server at ai.swi-prolog.org/mcp for lookup".
- Links to:
  - the style guide for models (§3c item 3, written elsewhere);
  - getting started;
  - the manual chapters as `.md`;
  - the library index (`/llms/libraries.md`: one line per library with its
    summary);
  - the predicate index (`/llms/predicates.md`: `name/arity`, library,
    one-line summary and a link to the `.md` page; about 2.7k lines,
    ~250 KB);
  - examples (`/llms/examples.md`).
- Generated from the running system, so it stays current; cached on the CDN.
- `llms-full.txt` (the whole manual) is optional and comes later.  Agents
  do better with the index plus fetching single pages.

## 3. Version information ("Since:")

The sources have almost none: 89 `@since`/`@compat` tags in `library/`,
and none in the manual.  Derive it instead:

- A script in swipl-devel walks the release tags.  For each tag it collects
  (a) the documented predicates in the manual (`\predicate` entries in
  `man/*.doc`/`.plx`) and (b) the export lists of `library/**/*.pl` and the
  packages.  Output: a table `PI → first release` (and "removed in", where
  there is one).  Releases from before the git history get "≤ oldest tag".
- Also record when options appeared, for the predicates where that matters
  most (`format/2`, `open/4`, `read_term/2`, `http_open/3`, ...).  This can
  be a later round.
- Deprecation comes from `library(backcomp)` and the `deprecated` markers,
  with the replacement shown on the page (this ties in with §3e).
- Ship the table with the docs so the MCP server and `help/1` can use it
  too.

## 4. Examples

The examples already appear on the HTML pages (`examples.pl`, 33 files in
plweb-examples).  They go into the `.md` pages as well, and they need to be
*verified* and *many*.

### 4a. A checker and CI for plweb-examples

- One checker, merged from the pilot scripts in
  `/tmp/claude-1000/s/148512195072/scratchpad/pilot/tools/` and `work/verify.py`.
  It drives a real toplevel on a pty with `swipl -f none` (the personal
  `init.pl` changed answers), answers `;` until the last answer, and has a
  timeout (an uncaught error starts the tracer and hangs).
- Fix the semantics: a file is **one toplevel session**; program blocks are
  consulted in order; ```` ```text ```` blocks are data, not code; printed
  output is part of the expected answer; for errors only the first line is
  compared; a marker excludes environment-dependent answers from the check.
- Run it as a GitHub Action in plweb-examples on every PR, using the swipl
  Docker image, and against new releases.
- It already finds bugs in the existing hand-written examples:
  `usage/lines-as-list.md` binds `Lines` but shows `Words =`, and
  `core/dynamic.md` leaves out the `true.` answers.

### 4b. Mining examples with an LLM: pilot results

Corpus on this machine, after deduplicating by content: about 13.5k unique
`.pl` files and 7.5M lines.  It covers swipl-devel, ~220 projects in
~/src/prolog, the installed packs and the full pack mirror.  How often each
documented predicate name is used:

| files using the name | predicate names |
|---|---|
| ≥ 100 | 316 |
| 20–99 | 444 |
| 5–19 | 836 |
| 1–4 | 533 |
| 0 | 62 |

These counts are 2–10× too high.  They include copies (debian/tmp trees,
forks), tests and local predicates with the same name.  Counting with the
cross-referencer would fix that.

Pilot: three agents, 15 predicates, from very common
(`setup_call_cleanup/3`, used in 1,266 files) to nearly unused
(`ord_selectchk/3`, 2 real call sites).

- **Output:** 28 example files with 89 queries.  Every answer reproduces in
  the real 11.1.1 toplevel, under the checker of the agent that wrote it,
  and every program loads without warnings.
- **Checking was necessary.** Before it, about 1 in 6 predicted answers was
  wrong: determinism (`true.` vs `true ; false.`), semantics (a nested
  counter gave 4, not 3), unstable output (thread ids), escape mistakes.
  Every one was caught and fixed by running the query.
- **The text is where the risk remains.**  Three false or misleading
  sentences and one badly named helper passed the checker; the agents
  caught them only on self-review.  A human, or a second step that turns
  each claim in the text into a query and runs it, is still needed.
- **Mining adds value beyond the docs.**  It finds the patterns people
  really use:
  - temporary clauses with `asserta/2` + `erase/1`;
  - waiting for a process in the cleanup of `setup_call_cleanup/3`;
  - prefix and suffix tests with `sub_string/5`;
  - the trailing-slash rule of `uri_edit/3`.

  It also finds common misuse, which makes good "when not to" sections:
  nested `nb_setval/2` counters, `nb_setval/2` in a directive used from
  other threads, `append(_, [X], L)` instead of `last/2`.  And it shows
  what the docs stress too much: mode-directed tabling is barely used.
- **For rare predicates** the corpus adds little; the examples come from
  the source and from testing edge cases by hand.  These need more review.
- **Side product: documentation and library bugs.**  The pilot found these:
  - `uri_edit/3`: `nid/1` and `nss/1` set the fragment; `search(_)` raises
    an instantiation error although a variable is documented to remove
    the component; `query/1` is undocumented.
  - The `min_member/3` comment says "equivalent to max_member/2".
  - The `setup_call_cleanup/3` doc example shows `Det = yes ;`; 11.1.1
    prints `Det = yes.`.
  - `help(table/1)` gives a syntax error (needs `(table)/1`); its option
    list leaves out `monotonic`, `lazy` and `opaque`.
  - `phrase_from_file/2`: the example has no answer, and the text has the
    typo "notable allows".
  - `dict_pairs/3` says the pairs must be "ordered" (they need not be) and
    does not mention the duplicate-key error.
  - `term_factorized/3` says "every subterm" but never factorizes atoms.
  - `aggregate_all/3` does not say that `sum`/`max`/`min` evaluate
    arithmetic.
- **Cost:** about 20–25k tokens and 2–4 minutes of agent time per
  predicate.  Review takes 2–5 minutes per file for common predicates and
  10+ for niche ones.

**Conclusion:** yes, LLMs can do this, *if* every answer is verified by
running it.  The cost limit is review time, not generation.  For ~760
predicates with ≥ 20 uses at ~2 files each, that is roughly 50–100 hours of
review.  So prioritise, and spread the review.

### 4c. Pipeline

1. **Priority list:** real usage count (xref-based) × no example yet.
   Add the predicates where people often reinvent or misuse things (§3a),
   and the 198 predicates with user comments (on the HTML manual pages)
   that contain code; there are 225 such comments in the local `post.db`
   (Jan 2024 copy).  Those comments are a second source, after the
   authorship and licence question is settled.
2. **Generation:** batches of ~5 predicates per agent run, with the
   pilot's instructions, the corpus index and the checker.  The agent
   also writes a short provenance note (corpus sites used, swipl version
   checked) and a list of doc bugs found.
3. **Checker plus a claim-checking pass** by a second model.
4. **One PR per library** to plweb-examples; human review on GitHub.  This
   can be opened to the community (Discourse call for reviewers).
5. **Doc bugs** go into swipl-devel issues or fixes as a by-product.
6. **On the site:** `/examples/pull` reindexes as now, and the `.md` pages
   pick the examples up automatically.

## 5. Order of work

1. Decisions in §0, the checker and CI for plweb-examples, and fixing the
   existing examples.  Small.
2. The Markdown renderer in swipl and the `.md` handler in plweb, with
   `Load:`, modes and examples.  This gives the most value for agents.
3. `llms.txt` plus the predicate and library indexes.
4. The since/deprecated table, from the swipl-devel tag-mining script.
5. Example generation in review-sized batches.  Start with the pilot's 28
   files, then the top ~200 most-used predicates.
6. Point the MCP `predicate_help` tool at the same renderer and data.

---
name: prolog-examples
description: Write verified usage examples for SWI-Prolog predicates for the examples collection in data/git/examples (shown on the manual pages of www.swi-prolog.org), by mining real uses from the Prolog code on this machine. Use when asked to write or create examples for a predicate (e.g. "examples for partition/4"), or for a group of predicates - a library ("library(pairs)"), a file, or all exported predicates in a directory.
---

# Writing examples for SWI-Prolog predicates

Examples live in `data/git/examples` (the plweb-examples repository, a
submodule of plweb).  Read its `README.md` first: it defines the file
format, which `tools/check_examples.pl` verifies.  All tools below are
in `data/git/examples/tools` and are run from that directory.

The examples are 0BSD licensed and are copied into other people's code.
They must teach a *pattern* found in real code, in **newly written**
code.  Never copy code from the corpus.

## Setup (once per session)

1. In `data/git/examples`, work on a branch, never on master:
   `git switch -c examples/<topic>` (or reuse the branch the user
   names).  Do not push unless asked.
2. The corpus list is `~/.cache/swipl-examples/corpus.txt`.  If it
   is missing or older than a week, run `tools/corpus.sh`.
3. The checker needs xpce.  If neither `DISPLAY` nor `WAYLAND_DISPLAY`
   is set, prefix it with `SDL_VIDEODRIVER=dummy`.

Never write notes, reports or other `.md` files inside the examples
repository: examples.pl indexes **every** `.md` file there as an
example.  Use the scratchpad.

## One predicate

1. **Docs.**  Read the documentation: `swipl -g "help(Name/Arity)" -t halt`
   (for operators: `help((table)/1)`).  For library predicates also
   read the PlDoc comment in the source.  Note what the docs already
   show; the examples must add to it, not repeat it.
2. **Existing examples.**  `grep -rl "Name(" --include=*.md .` in the
   repository.  Do not duplicate them; you may extend coverage.
3. **Mine.**  `swipl tools/usage.pl --max=30 Name/Arity` prints the
   number of clauses and files using it and a spread-out sample.  Use
   `--max` and `--lines` to see more.  Read enough uses to find:
   - the 2-3 most common *realistic* usage patterns;
   - misuse, and code that reinvents the predicate (good material for
     a "when not to use it" section);
   - what the docs stress but nobody uses, and what is used but not
     documented.

   The counts include tests, benchmarks and the defining library.
   For rarely used predicates (a handful of real uses) the corpus adds
   little: work from the source and test the edge cases yourself.
4. **Plan the files.**  1-3 files per predicate:
   - the primary example, named `<name><arity>.md` (e.g.
     `partition4.md`), for the most common realistic use.  If that
     file exists, do not overwrite it;
   - secondary examples named `<name>-<topic>.md` or
     `<name>_<topic>.md`, for other patterns or "when not to use it".
   - Place them under `core/` (built-ins), `library/` (the main
     library), `packages/<package>/` or `usage/` (a small task using
     several predicates).
5. **Write.**  A `# Title`, a few sentences, program blocks and query
   blocks.  Keep it short: a reader should take it in at a glance.
   - The first line of every new file is `<!-- unapproved -->`.  The
     site marks such examples as not yet reviewed; Jan removes the line
     when approving the example.  Never remove it yourself.
   - Prefer a small realistic task over a toy.  Use generic names.
   - Name a relation after its arguments, in their order:
     `aged_names(Age, Names)`, not `names_aged(Age, Names)`.
   - Use modern, idiomatic SWI-Prolog: no `assert/1`, `not/1`,
     `concat_atom/3` or other legacy idioms.  Use library predicates
     instead of hand-written loops, `aggregate_all/3` for counting,
     strings for text, dicts where they fit.
   - Anonymous dicts use the tag `#`: write `#{a:1}`, not `_{a:1}`, and
     `dict_pairs(Dict, #, Pairs)` or `dict_create(Dict, #, Pairs)`
     when creating a dict.  `_` is fine when only reading a dict whose
     tag does not matter.  Write a space between a symbol character
     and `#{`: `location: #{file:F}`, `X = #{a:1}`.  Without it,
     `:#` or `=#` is read as one atom and the clause does not compile.
   - Follow the style guide in README.md.  It includes rules learned
     from reviews: no findall/3 over member/2, facts instead of
     memberchk/2 on a fixed list, explicit imports of library(apply)
     and library(yall) with `{Free}/` for lambdas,
     abolish_table_subgoals/1, arithmetic predicates for numbers,
     backquoted operators and site-relative links to the
     website (`</pldoc/man?section=...>`).  For
     collecting, counting or checking solutions follow the table in
     `usage/collecting-solutions.md` of the examples repository.
   - Use the simplest form of a predicate: only request what the
     example uses (e.g., no `process(PID)` without process_wait/2).
   - Every remark must support the point of the example.  Leave out
     side remarks (e.g., on the order of answers).
   - Where they exist, point at the ISO equivalent and at the more
     traditional approach (e.g., sub_atom/5 and DCGs for sub_string/5).
   - In DCG bodies, match a known list with `string(L)` rather than a
     bare variable.
   - Code that shows a mistake or pitfall goes in a ```` ```wrong ````
     block (rendered with a red border, still checked).  Show the
     right way in a separate normal block.  Use different predicate
     names for the wrong and right versions: all program blocks are
     loaded together.
   - Lines of programs and queries are at most 64 characters; the
     checker reports longer ones (`WIDTH`).  Break long queries over
     several lines, aligned as the toplevel would.
   - Start program blocks that use library predicates with
     `:- use_module(library(...)).`  It documents where the predicate
     comes from (essential for readers and for LLMs).
   - Show answers exactly as the toplevel prints them with default
     settings (`swipl -f none`): spaces after commas in lists,
     `true.`/`false.`, alternatives separated by `;`, final `false.`
     when a choice point remains.  **Never guess determinism or
     answers: run the queries.**
   - No answers that depend on the environment: absolute paths, time,
     random numbers, thread ids (bind these to `_Name` variables so
     they are not printed), platform.  Only as a last resort end the
     query with `% unchecked`.
   - Files the example reads go in a ```` ```text ```` block, preceded by
     a line such as ``Given `app.conf`:`` (see README.md).
   - One program per file.  If you need two versions of a program, use
     different predicate names or two files.
6. **Check.**
   - `swipl tools/check_examples.pl -v file.md` must PASS.  On a DIFF,
     find out *why*: the answer may teach you something about the
     predicate.  Do not just paste the output if you do not understand
     it.
   - `swipl tools/overlap.pl file.md`: a hit is acceptable only for a
     generic line (a head, a call template).  Otherwise rewrite.
7. **Check the text.**  The checker does not check the prose.  For
   every factual statement in the text (what fails, what raises which
   error, what is deterministic, what is faster), run a query in a
   scratch file that demonstrates it.  Check that predicate names in
   the example describe what the code does.  This step caught several
   false sentences in the pilot.
8. **Report** for each predicate, in the scratchpad or in your answer:
   the corpus counts, the corpus files that inspired each example
   (`path:line`), discrepancies or bugs found in the documentation or
   the library (with file and line), and what a reviewer should look
   at.

## A group of predicates

1. **List targets.**  `swipl tools/targets.pl --missing Target ...`,
   where Target is `library(pairs)`, a `.pl` file or a directory.
   Columns: predicate, library, corpus files using the name (an upper
   bound), existing examples.  Add `--min=N` to drop rarely used
   predicates.
2. **Select.**  Drop predicates that have no documentation (no
   `help/1` entry), are deprecated, or need resources the checker
   cannot provide (network, GUI, external programs); list them as
   skipped.  If more than ~20 predicates remain, show the user the
   ranked list and the expected cost (roughly 25k tokens per
   predicate, and 2-5 minutes of review per file) and ask how many to
   do.
3. **Fan out.**  Split the list into batches of about 5 related
   predicates (same library).  Run at most 4 batches at a time, each
   in a subagent (Agent tool, general-purpose).  Give each subagent:
   - the absolute path of this file, with the instruction to follow
     "One predicate" steps 1-8 for each predicate (the setup is done);
   - its predicates, the repository directory and the branch;
   - that other agents write to the same directory: create only new
     files for its own predicates, and do not run git;
   - that its final reply must be the step 8 report.
4. **Collect.**  When all batches are done:
   - run `tools/check_examples.pl` and `tools/overlap.pl` over all new
     files, and fix or drop what fails;
   - commit per library on the branch.  The commit message lists the
     predicates and says that the examples were LLM-generated from
     corpus usage, checked with the swipl version used (`swipl
     --version`), and need review.
5. **Summarise** for the user: files per predicate, skipped predicates
   and why, the attention points for review, and the documentation
   and library bugs found, grouped by source file.  Offer to fix or
   report the bugs.

## Review notes

The reviewer (Jan) asks for changes with notes in the example files:
HTML comments starting with `review:`, possibly over several lines,
e.g.

    <!-- review: use a real world data source rather than
         a toy list -->

When asked to "process the review notes":

1. Find them: `grep -rl -- '<!-- review:' --include='*.md' .` in the
   examples repository.  /examples/review on the site also lists them.
2. Rework each example as the note asks, following the rules above,
   and run `tools/check_examples.pl` on it.
3. Remove the notes you addressed.  Keep `<!-- unapproved -->`: only
   the reviewer approves.  If a note is unclear or you disagree, keep
   it and say why in your summary.
4. Commit per batch; list the files and notes handled.

## Learning from reviews

When asked to "learn from the reviews":

1. Find the reviewer's changes to examples written by an agent: commits
   on master that remove `<!-- unapproved -->` or change files that
   carried it (`git log -p -- '*.md'`, compare with the version from
   the generating commit).
2. Classify the changes: wording, length, choice of scenario, idiom,
   layout, rejected examples (deleted files).
3. Turn changes that recur, or that the reviewer explains, into rules:
   in this skill, or in the README style guide when they apply to
   human authors as well.  Do not turn one-off edits into rules.
4. Show the proposed rules to the user before committing them.

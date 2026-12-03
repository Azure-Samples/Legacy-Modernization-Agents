# Teach the parser

**Last updated**: 2026-12-03

![Teach the parser: ./doctor.sh rekt-full, dialect teaching, AI Loop, Estate Mission Control and AST Explorer](images/teach-the-parser-demo.gif)

Sites add their own words to COBOL: a preprocessor include such as `+INCLUDE`, a legacy
statement without a closing keyword (`EXAMINE`, `EXHIBIT`, `TRANSFORM`, `NOTE`), or a site
`EXEC <kind> … END-EXEC` interface. Starforge expands CA Panvalet `++INCLUDE <member>` and
CA Librarian `-INC <member>` (including columns 1–6) in its pre-COBOL library directive
stage before COBOL lexing, reads `READY TRACE` / `RESET TRACE` directly, and does not guess
what unknown site words mean. A program that holds one is marked **Partial**, and the place is listed.
`./doctor.sh teach-parser` lets you teach Starforge such a word with your own AI
endpoint. It runs automatically once you have agreed for an estate, and saves a rule only
when the rule passes its check. `--review` lets you decide every step yourself. Rules stay
on your machine by default; promoting a generic rule into git or sharing a note with the
Starforge team is your choice.

Starforge is the only parser, so teaching applies to every parse.

The [flowchart in the README](../README.md#teach-the-parser-flowchart) shows the whole loop, what
leaves your machine and where each step is recorded.

## Failure categories

Before running the teach loop, Starforge separates every diagnostic into four failure categories:

| Category | Examples | Handled by `teach-parser`? |
|---|---|---|
| `preprocessor` | Unsupported or unknown library directives (`++CONTROL`, `++WRITE`, `-OPT`, `%ACTIVATE`, `++INCLUDE A,B`), malformed `COPY`/`REPLACE` | **No** — reported separately in `teach-parser report` and surfaced as `preprocessor-directive` hard blocks in assisted planning |
| `resolution` | Missing copybook or `++INCLUDE`/`-INC` member, include cycle, depth limit | **No** — supply the missing member |
| `parser` | Unknown dialect statement, site `EXEC` block, or COBOL syntax error | **Yes** — grouped and verified by `teach-parser` |
| `semantic` | Unresolved data/file/SQL/CICS binding on parsed code | **No** — handled by dependency evidence and assisted assumptions |

Keeping `preprocessor`, `resolution` and `semantic` diagnostics out of `teach-parser` ensures the AI loop never mutates parser rules to mask missing copybooks or unexpanded library management decks.

## Commands

```bash
./doctor.sh teach-parser report      # list unread parser places + separate preprocessor/resolution counts
./doctor.sh teach-parser             # same as "run": teach automatically (asks once per estate)
./doctor.sh teach-parser run --review  # decide group by group what is sent and saved
./doctor.sh teach-parser run --agree   # agree without a prompt (for scripts); remembered
./doctor.sh teach-parser list        # show shared and site-local taught rules and notes
./doctor.sh teach-parser promote <id> # promote a generic rule into git-tracked contracts/starforge-dialect.json
./doctor.sh teach-parser remove <id> # remove a site-local rule; the next parse reads without it
./doctor.sh teach-parser share <id>  # write a note for the Starforge team; sends nothing
./doctor.sh teach-parser share <id> --github  # show the note, confirm, post it as an issue
./doctor.sh teach-parser forget      # withdraw your agreement; the next run asks again
```

After `rekt-parse` or `rekt-full` with Starforge, doctor lists the places it could not
read and then teaches as `STARFORGE_TEACH` says (shell or `Config/ai-config.local.env`). In
`rekt-full`, teaching and any re-parse happen before Neo4j ingestion so the graph receives
the taught ASTs in one pass, and a final `Next:` summary at the end of `rekt-full` distinguishes
unread dialect syntax (`./doctor.sh teach-parser`) from missing copybooks or unmapped runtime
dependencies (`./doctor.sh convert-only --dry-run`):

| `STARFORGE_TEACH` | After a Starforge parse |
|---|---|
| `auto` (default) | Teaches automatically. Without your agreement for the estate it asks once; with no terminal it stops and sends nothing. If a rule is saved, it parses again. |
| `review` | Offers to teach group by group, then asks before parsing again. Needs a terminal. |
| `off` | Only lists the places and prints the command. |

## Agreeing once per estate

The first automatic run for an estate shows one excerpt exactly as it would be sent and
asks: `[y]es` sends now and in later runs, `[r]eview` switches to group-by-group for this
run, `[n]o` sends nothing. Your answer is kept for those estate folders, what they hold
(their top-level folders, and whether loose files sit beside them) and that endpoint in
`Config/starforge-teach-consent.local.json`, which git ignores. When `source/` itself is the
estate, the answer also keeps a sha256 of its program and copybook file names (not their
contents), because folders such as `cbl/` and `cpy/` look the same in every estate. A new
estate folder, another estate copied into the same folder (for example a different single
estate in `source/`), added or renamed files in `source/` itself, or a different endpoint asks
again. `forget` deletes the file.

## What happens in `run`

In automatic mode each group is sent without a question, the rule is checked over the
whole estate, and it is saved only when the check passes (steps 4 and 6 below happen on
their own). Site statements are kept as *effects unknown*. The terminal prints one line per
step; the full text is in the run record (see the portal section). `remove <id>` takes a
rule out again.

With `--review`, for each group of places with the same problem and word:

1. Doctor shows the exact text it would send and the endpoint and model it would go to.
   Names chosen by your site are replaced by `W1`, `W2`, …; comments and the contents
   of literals are removed. It is still your code's structure, so your endpoint's own
   data terms apply. The endpoint is the one set up by `./doctor.sh setup`.
2. You answer `y` to send, `s` to skip, or `q` to stop. Nothing is sent without `y`.
   A rate limit or a short outage is retried with the same text (at most three tries).
   If the call still fails, nothing is saved for that group and the run moves on. When
   two groups in a row fail, the run stops (see [Cost and limits](#cost-and-limits)).
   Text your AI has answered before is not sent again (see [Answers are reused](#answers-are-reused)).
3. Your AI sorts the place into one of five categories:

   | Category | Meaning | Result |
   |---|---|---|
   | `dialect-rule` | A site or vendor word | A rule is proposed |
   | `source-error` | The code is wrong and would not compile | No rule; fix the source |
   | `not-cobol` | The file is not a COBOL program | Proposed only when the whole file fails from its first line |
   | `missing-copybook` | A copybook that was not found | No rule; add the copybook |
   | `parser-gap` | Valid standard COBOL that Starforge should read | No rule; a note for the Starforge team is written |

4. Starforge builds the rule from what it found itself (the word and the files); the
   AI only chooses the kind and where a statement ends. Sometimes the problem shows up
   just after the site word, for example when a `MOVE … TO X` without a period runs
   into it. Then the AI may point at the word by its placeholder (`W2`). Starforge maps
   it back to the real word on your machine, and only to a name from that excerpt.
   Starforge then reads the whole estate again with the rule. A rule is offered only
   when it fixes **every** place in the group and changes nothing else.
5. For a site statement, you are asked whether it can change data or decide what runs
   next. Answer `n` only if you are sure it does neither. Otherwise it is kept as
   *effects unknown*, and programs that use it stay Partial in the dependency evidence.
6. You choose whether to save it (`y`; the default is no).

## What is sent and what comes back

One message per group. The system text explains the five categories and asks for JSON
only. The group text looks like this (made-up example):

```text
Problem: Starforge expected a statement here (expected-statement).
Word at the place: XYZCALL
Places with the same problem and word: 12 in 4 program(s).
Copybooks missing in these programs: no.
Excerpt:
     120 |      MOVE W1 TO W2
     121 | (comment removed)
>>   122 |      XYZCALL W3 USING W4
     123 |      END-XYZCALL
     124 |      IF W5 = '...'
```

- The excerpt is the first place of the group with three lines before and after.
- Names your site chose become `W1`, `W2`, …; the word at the place is kept, because it
  is what is being taught. COBOL keywords, numbers and `PIC` strings are kept.
- Literal contents become `'...'`. Comment lines become `(comment removed)`, and `*>`
  comments are cut.
- File names, paths, program names and copybook names are not sent.

Your AI answers with one JSON object:

```json
{"category": "dialect-rule",
 "explanation": "XYZCALL is a site statement that ends at END-XYZCALL.",
 "rule": {"kind": "statement", "end": "END-XYZCALL"}}
```

`category` must be one of the five above. `explanation` is cut to 400 characters. `rule`
is read only for `dialect-rule` (and for `not-cobol`, which becomes a `notProgram` rule
only when the whole file fails from its first line). `rule.word` may name a placeholder
such as `W2`. Any other answer counts as unreadable: nothing is saved for that group.

## The check

Starforge, not the AI, decides whether a rule is kept. It builds the rule from the word and
the files it found, adds it to the current rules and reads the whole estate again. The rule
passes only when:

- every place in the group is read with it,
- no new unread place appears anywhere, and
- the rule is not used anywhere that was already read, so code Starforge read before is
  read the same way.

A rule that fails is shown with the reason and dropped. After a rule is saved, Starforge
reads the estate again, so one rule can also clear other groups before they are sent.

## What it never does

- It never sends anything before you agree for that estate and endpoint.
- It never lets the AI write a rule directly; the AI only picks a category, a kind and
  where a statement ends.
- It never gives a site statement invented effects. In automatic mode every statement is
  kept as *effects unknown*; only you can say `none` in `--review`.
- It never marks a file as not a program unless the whole file fails from its first line.
- It never shares a `notProgram` rule, and it never sends a note on its own.
- It never changes your source files.

## Answers are reused

Each readable answer is kept on your machine in `output/teach-parser/answers.json`
(git-ignored, at most 2000 answers, oldest dropped first). It is keyed by the AI service,
the endpoint, the model and the exact text sent. When a later run would send the same
text to the same endpoint and model, it uses the kept answer instead: the terminal says
`Nothing sent`, and the AI Loop shows the group as **reused**. The answer is still checked
against the estate as usual.

An answer that led to a saved rule is not kept, so after `remove <id>` the next run asks
your AI again. To ask everything again, delete `output/teach-parser/answers.json`.

## Cost and limits

- One call per group of places with the same problem and word, not per place.
- Only the excerpt (seven lines) and four short lines of context are sent.
- A call is tried at most three times (rate limits and short outages).
- Text answered before is not sent again.
- When two groups in a row fail their call after retries (for example a wrong key or a
  missing deployment), the run stops with status `stopped` and asks you to check
  `./doctor.sh setup`.
- There is no limit on the number of groups per run. Use `report` first to see how many
  groups there are, or `--review` to choose.
- The model is the chat model set by `./doctor.sh setup`.

Every call is logged with its tokens, model and AI service in
`output/.metrics/usage/teach.jsonl`. The portal's **Token usage** tab shows these as
**Teach parser** (the Parser part of the Parser / Code / Portal split).

## Undo

| To | Do |
|---|---|
| Take a rule out | `./doctor.sh teach-parser remove <id>`, then parse again |
| See what is taught | `./doctor.sh teach-parser list` |
| Withdraw your agreement | `./doctor.sh teach-parser forget` |
| Stop teaching after a parse | `STARFORGE_TEACH=off` |
| Ask your AI again for everything | Delete `output/teach-parser/answers.json` |
| Start from no rules | Delete `Config/starforge-dialect.local.json` |

Rule ids are `copy-<word>`, `stmt-<word>`, `exec-<word>` and `not-programs`.

## See a run in the portal

Each `run` is recorded in `output/teach-parser/<run>/teach.json` and shows up in the
portal's **🔁 AI Loop** tab as **Teach parser**. For each group you see the problem and
its first place, the exact text that was sent (or would have been, if you skipped it),
what your AI said, the proposed rule, the check over the whole estate and what was decided.
The header shows the endpoint and model, whether the run was automatic or reviewed by you,
and how many places were unread before and after, and the calls and tokens the run used.
A group answered from an earlier run is shown as **reused** ("Not sent"). A group that
left a note shows its id and the `share` command.
The record is updated after every step, so you can follow a run while it is going. It
holds the same text the terminal showed and stays on your machine under `output/`, like
every other scan result. A record that cannot be written never stops the run.

## Rule kinds

| Kind | Example | What Starforge does |
|---|---|---|
| `copyAlias` | `+INCLUDE MEMBER` (columns 1–6 or Area A/B) | Includes the member in the pre-COBOL library directive stage (CA Panvalet `++INCLUDE` and CA Librarian `-INC` are built in) |
| `statement` | `XYZCALL … END-XYZCALL`, `end: "nextStatement"` (`EXAMINE`, `EXHIBIT`, `TRANSFORM`), `end: "period"`, or `end: "comment"` (`NOTE`) | Reads it as one site statement (`comment` always has effects `none`; others have effects `none` or `unknown`) |
| `exec` | `EXEC SITELOG … END-EXEC` | Reads a site `EXEC <word> … END-EXEC` block in DATA or PROCEDURE DIVISION, with effects `none` or `unknown` |
| `notProgram` | Data or definition files in the program folders | Skips those files; they are not counted as programs (and assisted planning labels them `Not a program`) |

Statements and `exec` rules kept with `effects: "unknown"` stay Partial in strict evidence and convert in `assisted` mode as explicit `I<Program>PlatformBoundary` methods marked with `// ASSUMPTION: behaviour unknown: …`.

## Where rules are kept

Starforge loads two rule tiers and merges them on every parse (`--rules` may be passed more than once):

1. **Shared generic rules** in `contracts/starforge-dialect.json` (git-tracked) — vendor or mainframe dialect rules that contain no customer-specific paths or identifiers. Promote a verified local rule with `./doctor.sh teach-parser promote <id>` (`notProgram` rules and rules matching estate/sensitive names are refused).
2. **Site-local rules** in `Config/starforge-dialect.local.json` (git-ignored; override with `STARFORGE_RULES`) — site-specific words and `notProgram` exclusions that stay on your machine, taking precedence when a rule id exists in both files.

Starforge records the combined SHA-256 (`rulesSha256`) of the active rules files in the parse output, so results show which rules they were made with.

Everything else teaching keeps is also local:

| What | Where |
|---|---|
| Your agreement per estate and endpoint | `Config/starforge-teach-consent.local.json` |
| Run records | `output/teach-parser/<run>/teach.json` |
| Answers for reuse | `output/teach-parser/answers.json` |
| Notes for the Starforge team | `output/teach-parser/notes/` |
| Calls and tokens | `output/.metrics/usage/teach.jsonl` |

## Sharing with the Starforge team

Sharing is your choice, and nothing is ever sent on its own. A rule or a parser gap can
help other sites only if the Starforge team learns about it, so `share <id>` writes a note
to `output/teach-parser/notes/<id>.md`:

- **Rule notes** hold only the generic rule (kind, word, where a statement ends) and a
  made-up example. No reason, file names or paths.
- **Parser-gap notes** are written during `run` when your AI says Starforge should read the
  code. They hold the problem and the excerpt that was sent, with every name from your
  estate replaced by `NAME1`, `NAME2`, … and literals shown as `'...'`.
- **`notProgram` rules are never shared**: they only list your own files.

Before a note is written, it is checked against your estate: folder names, file names,
program ids and data names, plus the terms in `Config/sensitive-terms.local.txt` (one per
line, git-ignored). Common words such as `cobol`, `copy` or `src` are not counted. If the
rule word itself is also a name in your estate, the note uses `SITEWORD` instead and says
so; tell the team the real word only if it is not confidential. If anything else matches,
nothing is written. Read the note, then paste it into a GitHub issue yourself, or use
`--github`: it shows the note, asks `y/N`, and posts it with `gh issue create` to
Azure-Samples/Legacy-Modernization-Agents. The issue is public.

## Troubleshooting

| You see | Why and what to do |
|---|---|
| `Your AI endpoint is not set up` (exit 1) | Run `./doctor.sh setup`. |
| Nothing sent, exit 2, in a script or CI | No agreement for this estate and no terminal to ask. Run once in a terminal or add `--agree`. |
| `run --review … needs a terminal` (exit 2) | Review asks before each send. Use `report` in scripts. |
| `error: …` and `Fix or remove Config/starforge-dialect.local.json` (exit 2) | The rules file cannot be read. `list` shows what it holds; fix it or delete it. |
| `Two calls in a row failed after their retries` | The endpoint, key or model deployment is wrong or down. Check with `./doctor.sh setup`, then run again. |
| `The AI answer could not be used (…)` | The call failed after its retries, or the answer was not the JSON above. Nothing is saved for that group; the next run asks again. |
| A rule is shown but not saved | Its check failed: some places stay unread, or it changed code that was read before. The run record lists the places. |
| A group says `reused` and you want a fresh answer | Delete `output/teach-parser/answers.json`. A different endpoint or model is asked again anyway. |
| Programs stay Partial after a saved statement rule | Statements kept as *effects unknown* keep dependency evidence Partial on purpose. Use `--review` and answer `n` only when the statement can neither change data nor decide what runs next. |

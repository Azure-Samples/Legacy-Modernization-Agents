**Last updated**: 2026-12-01

# Dependency Health and Semantic Flow Explorer

This feature answers one question: **which programs can be converted safely right now?**

Every other portal surface is model-assisted and therefore probabilistic. This one is not. It reports only what the parser actually observed — parse fidelity, resolved CALL/COPY edges, JCL job chains and paragraph-level flow — so that conversion order can be decided from evidence rather than from an LLM's summary of the estate.

It is a **preview feature**, like the REKT scan it reads from. Five subviews are labelled placeholders whose endpoints ship with later features; see [Placeholders](#placeholders).

---

## Dependency eligibility: assisted, strict and draft

Fidelity and AST presence are inspection signals, **not conversion authorization**. The gate
reads each selected program's parser evidence before any model call. Choose the mode with
`--dependency-mode`, `CONVERSION_DEPENDENCY_MODE` or `ConversionSettings.DependencyMode`.

### Assisted (default)

Assisted converts what can be converted safely, says what it assumed, and blocks only what
cannot be converted. Each program gets exactly one label:

| Label | Sent to the AI | Meaning |
|---|---|---|
| **Verified** | yes | Complete evidence; the same programs strict mode would pass. |
| **Converted with assumptions** | yes | Only assumable gaps (below). Every assumption is listed in the plan, the prompt, the code and the report. |
| **Blocked** | no | At least one hard block, shown with what, where, why and the fix. |
| **Skipped: low confidence** | no | Only assumable gaps, but too many of them. Listed with the reasons for a person to check. |

**Hard blocks** (the program is not sent):

| Category | Examples | Fix |
|---|---|---|
| Code the parser could not read | syntax errors, a `PROGRAM-ID` with no closing period the parser did not repair | Fix the source at the line given, or teach Starforge the construct (`./doctor.sh teach-parser`), then `./doctor.sh rekt-parse`. |
| Missing copybook | any `COPY` that was not found, read or verified; a BMS map not found | Add the copybook to the source folder or an include path, then re-parse. |
| Invalid CICS | an `EXEC CICS` verb or option IBM does not define, unbalanced options | Correct the command, then re-parse. A valid IBM command that is only not mapped yet is **not** a block. |
| Stale evidence | no evidence, or the source changed after it was parsed | Run `./doctor.sh rekt-parse`, then plan again. |
| Inconsistent evidence | identity, schema or hash mismatch that a re-parse does not explain, placeholders, ambiguous targets, a file that is not a program | Check the file and the evidence named in the block. |

**Assumable gaps** (the program converts):

| Kind | Examples | How it converts |
|---|---|---|
| Platform operation with unknown behaviour | a valid CICS command without a contract yet (`START`, `GETMAIN`, `SYNCPOINT ROLLBACK`, …), a file, queue or transaction missing from the CSD, MQ calls | A call to the generated `I<Program>PlatformBoundary` method. The method's comment says "behaviour unknown" with the operation and operands. |
| Dynamic CALL | `CALL WS-PGM` whose target the parser cannot resolve | A boundary method for the call. |
| Inferred Db2 table | a table with no DDL and no DCLGEN | Columns are inferred from the program's SQL and host variables and marked "inferred". |
| Callee not converted | a callee that is blocked, skipped, not selected or has no source | The caller converts and calls it through its call-target interface (`I<Callee>Service`). A blocked callee never blocks its caller. |
| Parser repair | the parser repaired the source (for example it assumed a missing period after `PROGRAM-ID`, listed in `<program>.report/parse-warnings.json`) | Converts from the repaired reading; fix the source to remove the assumption. |

A caller of a program converted with assumptions gets a note ("converts in this run with its own
assumptions"). Gaps that the evidence lists for indirect callees are judged on the direct callee.

The converter prompt lists each assumption and the boundary interface. The AI must call the
boundary method and must not invent the behaviour. Generated Java and C# mark every such call
with `// ASSUMPTION:` so you can find them with `grep -rn "// ASSUMPTION:"`. Runs with
assumptions are reported as **Converted with assumptions**, never Verified. Parity does not count
behaviour that is an explicit assumption as missing; everything else is measured as before.

**Low confidence.** A program is skipped when it has more than `CONVERSION_ASSUMPTION_LIMIT`
assumptions (default **12**), or when more than `CONVERSION_ASSUMPTION_SHARE` of its procedure
lines are operations with unknown behaviour (default **0.5**). Settings: `ConversionSettings.AssumptionLimit`
and `AssumptionShare`. A dozen boundary methods is about what a reviewer can check in one sitting;
above half the logic, the AI would mostly be writing glue around unknowns. Notes about converted
callees do not count. Parser repairs count toward the limit, not the share.

**Order.** Programs convert leaves first (callees before callers; cycles are broken by name), so
call-target interfaces come from converted code where possible.

**Files.** The run writes `assisted-conversion-plan.json` and `assisted-conversion-plan.md` to the
output folder before any model call. The plan and the migration report's **Assisted conversion**
section have the sections **Verified**, **Converted with assumptions** (each assumption),
**Blocked** (what, where, why, fix), **Skipped: low confidence** and **Needs re-conversion**. The terminal summary shows counts per label
and the top block reasons with an example and the fix.

**Re-conversion.** `assisted-conversion-record.json` records, per converted program, its label,
assumptions, the source, export and definition hashes it was converted with, and the run that
converted it. It also records the source folder and the target (`Java/Quarkus`, `Java/Spring` or
`C#`). When the evidence improves (a taught rule, a new copybook, DDL or contract), the plan lists
the programs whose label, assumptions or hashes changed under **Needs re-conversion**, with the reason.

**Incremental runs.** An assisted run reads the records of the earlier runs under the same language
folder (`output/java/*`, `output/csharp/*`) for the same source folder and target; for each program
the newest record wins, so runs of different slices add up. A program that converts now with the
same label, assumptions, source and evidence as at its last conversion is **unchanged**: it is not
sent to the AI. Its generated files (from that run's `generated-source-map.json`) and that run's
copybook classes are copied into the new run folder, so the folder is complete and the compile gate
builds everything; copybooks this run converts replace the copied ones. If the earlier files are
gone, the program converts again. The new record and source map keep the copied programs, so the
next run can skip them again. The terminal, the plan, the report (**Unchanged, skipped**) and the
portal run detail say how many programs were unchanged and skipped. When every program is
unchanged, nothing is sent to the AI and nothing is copied; the run ends with "Nothing changed" and
the plan says which run holds each program's output. `--reconvert-all` (or
`CONVERSION_RECONVERT_ALL=true`, `ConversionSettings.ReconvertAll`) converts everything again.
`--clean-output` deletes the earlier runs and so their records. Each incremental run that writes
generated output retains carried entries in `generated-source-map.json`, carries evaluated
`conversion-parity.json` entries forward with a deduplicated `"Carried unchanged from <ConvertedIn>."`
note (falling back to live evaluation from disk if no earlier parity entry exists), and recomputes
parity summary totals across newly converted and carried programs. Carried files also participate in
compile-gate repair: if compile repair edits a carried file or a bound copybook's generated output
changes, post-compile parity re-evaluates the affected program from disk instead of reusing its old
score, and `assisted-conversion-record.json` updates `ConvertedIn` when a carried program's own file
was modified. When every program is unchanged (`NothingToConvert`), output and `conversion-parity.json`
remain in the earlier run folder that produced them.

`dotnet run -- dependency-plan --source source --facts output/rekt` plans without a model and
prints the labels, counts and top reasons (`--output <dir>` also writes the plan files, `--mode draft`
plans draft, `--record output/java` or a run folder compares with earlier runs, `--target`,
`--programs` and `--reconvert-all` match a run) and says whether strict mode would pass.
`./doctor.sh … --dry-run` runs it for the selection.

### Strict and draft (opt-in)

`strict` rejects any incomplete dependency domain, diagnostic,
missing/stale hash, invalid artifact or placeholder contamination for the selected batch.

Explicit `--dependency-mode draft` (or `CONVERSION_DEPENDENCY_MODE=draft`, or
`ConversionSettings.DependencyMode: "draft"`) isolates independently justified **whole programs**.
It does not relax any program's strict evidence requirements. One blocked program no longer
prevents an unrelated fully evidenced program from converting. A selected blocked callee also
blocks its callers. Copybooks remain definition inputs, never standalone draft implementations.
Missing COPY may affect shared fields and control flow; no safe routine, fabricated layout or
affected-routine count is inferred. Finer isolation requires deterministic usage/control-flow
evidence not currently available in this contract.

Draft mode skips reverse engineering/reused context and JCL entry-point generation. It requires
a fresh empty output folder, writes `draft-conversion-plan.json` and `DRAFT-NOT-VERIFIED.txt`
**before model conversion**, and keeps successful subset runs `Partial`, never verified.
The plan identifies each source-relative program, exact missing evidence/input, blocker category
(`artifact-blocker` vs assessable `coverage-gap`), reason and corrective action.
Each gate-derived blocker also preserves its exact `raw` diagnostic. Descriptions distinguish
an unresolved named COPY, a missing callee, an unreadable SQLCA caused by an unavailable
provider, unsupported CICS/file-I/O contexts, domain-specific partial coverage, source/hash
mismatches and missing artifacts; each requires its own corrective action rather than a
generic instruction to supply inputs.
Routine/location are null unless measured; this planner establishes no routine-level impact.
No eligible programs means a persisted blocked plan and zero model conversion calls.
Unsupported SQL/CICS/file-I/O coverage never becomes ready merely by choosing draft.

Portal launch requests (`/api/runs/start`, `/api/estate/slice/convert`) accept
`dependencyMode: "assisted" | "strict" | "draft"` (default `assisted`); Mission Control's policy selector chooses it.
`GET /api/estate/draft-plan` without a scan ID remains a read-only assessment of the **configured local source and
`output/rekt` evidence**, explicitly not a historical graph snapshot. It makes no model calls,
parser executions or graph mutations. Graph diagnostics alone cannot establish either strict
or draft eligibility; current source/export/definition hashes and coverage must be validated locally.
AST Explorer keeps evidence and diagnostic text collapsed behind **Evidence & diagnostics**
by default, leaving the graph and source visible. Expand it to inspect blockers or run the
read-only assessment; no diagnostic information is removed.

The AST assessment button always supplies the selected file's `scanRunId`. The server resolves
that named graph scan's completed ingestion record to its recorded native manifest, verifies
that its prepared-source/artifact paths match ingestion, and assesses the manifest's frozen
original sources and artifacts, restricted to the manifest's exact program list (frozen COPY
search inputs can contain additional programs outside that scan). Paths must stay in the named local evidence folder; linked
paths and caller-supplied filesystem paths are not accepted. The response identifies the scan
and manifest, and the UI shows the selected program's blockers rather than another scan's plan.
Missing, unavailable or mismatched bindings return **409 `snapshot-evidence-binding-unavailable`**
with `missingEvidence`, `reason` and `action`; there is no default-directory substitution.
This is a read-only assessment of snapshot inputs, not authorization to convert newer disk bytes.
Changing eligibility does not authorize paid model use: starting a conversion remains a separate
user decision. No model conversions were performed to validate this policy.

Eligible draft programs receive their exact hash-bound `COPY` definitions through
`VerifiedCopybookContext`, called by the shared prompt injector for direct/chunked Java and
C# converters. Definitions remain context/required model declarations, not standalone
conversion units. This mandatory draft context is independent of `ENABLE_REKT_CONTEXT`,
revalidates hashes, excludes unrelated copybooks and bypasses estate-wide ownership/context
inference. A missing or changed required definition fails closed rather than silently omitting
its layout.

Offline planning without AI credentials:

```bash
dotnet run -- dependency-plan --source source --facts output/rekt --output output/new-draft-plan
```

For a frozen named snapshot, explicitly select its `inputs/source` and `artifacts` directories
and write the plan to a separate new directory. No source, evidence or graph data is changed.

## Why fidelity does not gate conversion alone

A program with missing copybooks may still have useful AST structure, while its field layouts
and control flow remain unverified. Never fill that gap with compiling stubs. These legacy
fidelity buckets describe structure, not dependency readiness or behavioral equivalence:

| Fidelity | Meaning | Safe to convert |
|---|---|---|
| `full` | Recorded full structural fidelity | Requires local dependency/hash validation |
| `partial` | AST built, some evidence unresolved | Inspect gaps; no routine isolation inferred |
| `deps-only` | Dependencies extracted, no usable AST | No — resolve copybooks, re-scan |
| `failed` | Parser could not process the file | No — dialect or format problem |
| `not-parsed` | No recorded parse evidence | No — produce parser/export evidence for the exact source |

`ReadinessScore` weights these as `full × 1.0 + partial × 0.5 + deps-only × 0.25`, over non-copybook programs only. `CoveragePct` is the stricter `full ÷ total`. Copybooks are excluded from both because they are includes, not conversion units, and counting them inflates readiness with work that does not exist.

### Fidelity is reported with its source

The same fidelity value carries very different weight depending on where it came from. A value read from the scan cache was measured by the parser. A value inferred from the mere presence of a report directory was not.

```mermaid
flowchart TD
    A[Program] --> B{Scan cache entry?}
    B -->|Yes| C["scan-cache<br/>measured by the parser"]
    B -->|No| D{"facts.json<br/>confidence?"}
    D -->|Yes| E["facts<br/>recorded at fact-extraction time"]
    D -->|No| F{"Report dir or<br/>deps.json present?"}
    F -->|Yes| G["artifacts<br/>inferred from file presence<br/>capped at partial"]
    F -->|No| H["none<br/>not scanned"]

    style C stroke-width:3px
    style G stroke-dasharray: 4 4
    style H stroke-dasharray: 4 4
```

Each row carries a `FidelitySource` of `scan-cache`, `facts`, `artifacts` or `none`, and the UI weakens the badge for the latter two. An inferred value is never displayed as a measured one.

Artifact presence is capped at `partial` and can never yield `full`. A stub-backed parse — one where a missing copybook was replaced by a generated stub, so the structural facts are degraded — writes a report directory that is byte-for-byte indistinguishable in shape from a clean one: same `cfg/`, `flow_ast/` and `data_structures/` subdirectories. Since the artifacts on disk cannot separate the two cases, treating their presence as proof of a complete parse would report a degraded estate as fully ready. `./doctor.sh rekt-full` alone writes no scan cache, so this is the common path, not an edge case.

The scan cache is preferred because it is the only source that records a *parse outcome* rather than a by-product of one. It is keyed by basename under the `v1-basename` identity scheme, while facts use `v2-source-relative`. That mismatch is deliberate and is handled explicitly: when a basename maps to more than one source file, the cache entry is ambiguous and is **discarded** rather than attributed to an arbitrary one of them.

---

## The four surfaces

### Dependency Health

The estate-wide roll-up: fidelity buckets, readiness and coverage, missing copybooks with the programs that reference them, and blocked programs.

Missing copybooks come from `output/rekt/missing-copybooks.txt`, written by `doctor.sh` before parsing so that reduced coverage is explicit rather than discovered later. The file is truncated to empty when nothing is missing, which is a valid state and not an error.

### Dependency Topology

The CALL/COPY graph. Node size is lines of code, colour is fidelity, and COPY edges are dashed to distinguish an include from a transfer of control.

Edges whose target cannot be resolved to a known program are **not dropped**. They are listed separately as unresolved, because an unresolved CALL is usually a missing program rather than a parser artefact, and silently omitting it would make the estate look more complete than it is.

### Service Chain

JCL job steps down to the programs they execute and the copybooks those programs include.

```mermaid
flowchart LR
    J["JCL job<br/>NIGHTLY"] --> S1["EXEC PGM=<br/>CUSTRPT"]
    J --> S2["EXEC PGM=<br/>ACCTUPD"]
    S1 --> P1[CUSTRPT]
    S2 --> P2[ACCTUPD]
    P1 --> C1[CUSTREC.cpy]
    P2 --> C1
    P2 --> C2[ACCTREC.cpy]
```

Within an estate that has JCL, programs no job executes are rendered standalone rather than hidden — an unscheduled program is a real finding, since it is either dead code or invoked by something outside the scanned estate. An estate with no JCL at all is a different case: the view returns an explanatory note instead of a job-less program list, because "nothing is scheduled" and "there is no schedule to read" are not the same conclusion.

Jobs are read by the [JCL parser](jcl-job-facts.md), so procedures that are in the source are expanded, with their overrides, before steps are read. A step is read for three kinds of evidence, strongest first:

| Evidence | Example | Why |
|---|---|---|
| `EXEC PGM=` on the step card, or on a step of an expanded procedure | `//STEP010 EXEC PGM=CUSTRPT` | Names the program directly |
| `RUN PROGRAM(...)` in in-stream SYSTSIN | `RUN PROGRAM(PAYRB013) PLAN(...)` | DB2 batch runs under the TSO monitor, so the card names `IKJEFT01` rather than the workload |
| The step name, when a source file of that name exists | `//PAYRB016 EXEC PROC=PAYRP02P` | A PROC step is conventionally named after the program it runs; accepted only when corroborated by a real file |

In-stream data is read *before* the system-utility filter is applied, because `IKJEFT01` and the PROCs wrapping it are the monitor rather than the program to convert; discarding the step would discard the only record of what it ran.

Steps whose program cannot be determined — `EXEC PROC=` naming a procedure that is not in the scanned estate — are reported in `unresolvedSteps` rather than dropped, and the response note qualifies the standalone column accordingly. A standalone verdict is only sound once every step is accounted for; until then, absence of a caller is missing evidence rather than a finding.

Program names are matched allowing hyphens, so `EXEC PGM=CUSTOMER-INQUIRY` resolves to the program of that name. Strict JCL member names cannot contain a hyphen, but modernization estates routinely carry hyphenated COBOL names, and truncating at the hyphen silently drops every job-to-program edge.

Filters narrow by job or by program, and combine: requesting a program inside a job that never runs it returns an empty result rather than the program on its own, which would imply a schedule relationship that does not exist. Mermaid output is capped at 200 edges and flags the truncation only when edges were actually withheld; the JSON response always carries the complete graph.

### Semantic Flow Explorer

Per-program procedural detail: paragraphs, sections, PERFORM targets and SQL statements, from the AST the parser produced.

Where an artifact is absent this is reported plainly rather than rendered as an empty flow, because an empty diagram and a program with no artifacts look identical to a reader but mean very different things.

The graph-backed AST explorer counts only native `SECTION` and `PARAGRAPH` nodes.
`PARAGRAPHS` containers may group unsectioned paragraphs but are not sections;
`PARAGRAPH_NAME` children are names, not additional paragraphs. The overview and
status bar use the same deduplicated inventory. The structure API does not measure
statement counts: its count fields are `null`, with `statementCountsAvailable: false`,
and the UI displays **Unavailable**, not zero. The paragraph inspector follows only
`CONTAINS` edges and labels its descendant inventory **AST detail nodes**, not
statements; dialect wrappers and other parser nodes are not executable-statement evidence.
Generic `DIALECT` and `DIALECT_CONTAINER` types are labelled **Embedded** and
**Embedded container**, not SQL: the same native types also contain CICS statements.

The source summary excludes `.preprocessed`, `.rekt-staging`, and `.convert-*`
directory segments, using the same scratch-path rule as the program picker.
These derived parser/conversion copies are not additional estate members.

Graph ingestion loads native AST nodes before CFG relationships, regardless of
artifact directory ordering. Relationship totals count matched endpoints, not
attempted rows; native CFG edges whose endpoints are absent from the AST are
reported explicitly and are not fabricated or counted as loaded.

---

## How the data is read

```mermaid
flowchart TD
    subgraph Sources
        SRC["source/<br/>inventory"]
        CACHE["Data/rekt-scan.db<br/>parse outcomes"]
        ART["output/rekt/<br/>facts, deps, reports"]
        NEO["Neo4j<br/>bolt 7687"]
    end

    SRC --> R[RektEstateReader]
    CACHE --> R
    ART --> R

    R --> MI[ModernizationIntelligenceService]
    MI --> E1["/api/modernization/*"]
    NEO --> E2["/api/graph/rekt/*"]

    E1 --> UI[Portal]
    E2 --> UI
```

`RektEstateReader` is the single read path. It walks the source inventory first so that programs which were never scanned still appear — a program missing from the output directory is precisely the one a readiness score must not ignore.

Artifacts are resolved per program in this order, the first hit winning:

| Artifact | Location |
|---|---|
| Facts | `{rektDir}/{source-relative-path}.facts.json` |
| Report | `{rel}.report`, then `{basename}.report`, `{stem}.cbl.report`, `{stem}.report`, `{stem}.CBL.report` |
| Dependencies | `deps.json` within the resolved report directory |

The fallback chain exists because report directory naming has changed across scanner versions and older output directories remain valid input.

The basename-keyed steps of that chain are **skipped entirely when a basename is ambiguous**. Given `billing/CUSTOMER.cbl` and `legacy/CUSTOMER.cbl`, a flat `CUSTOMER.report` or `CUSTOMER-deps.json` cannot say which produced it, so neither program claims it and both report as unparsed. Attributing it to whichever was enumerated first would show a measured fidelity for a program that may never have been scanned.

Lines of code prefer `facts.summary.loc`. Failing that, line feed *bytes* are counted directly — the corpus contains files with unpaired CR and LF characters, which .NET's universal-newline handling splits on independently and double-counts.

Names are preserved exactly as the parser emitted them and compared case-insensitively. Normalising them for storage would make the UI disagree with the source.

---

## Endpoints

| Endpoint | Returns |
|---|---|
| `GET /api/modernization/dependency-health` | Fidelity buckets, readiness, coverage, missing copybooks, blocked programs |
| `GET /api/modernization/topology` | CALL/COPY nodes and edges, plus unresolved edges |
| `GET /api/modernization/service-chain` | JCL → program → copybook chains and Mermaid source. Optional `?job=` and `?program=` |
| `GET /api/modernization/flow/{**identity}` | Per-program procedural detail: `sections` (each with its `paragraphs`), `paragraphCount`, `performEdges`, `sqlStatements` (operation, tables, line) and `callTargets`, plus artifact-presence flags. Reads both the report-directory and flat REKT layouts |
| `GET /api/graph/rekt/runs` | Scan runs with file counts |

The `/api/graph/rekt/*` group reads Neo4j and degrades to an explanatory banner when the graph is unreachable. The `/api/modernization/*` group reads the filesystem and scan cache, and therefore works without Neo4j running.

---

## Using it

The views need REKT output. Generate it with:

```bash
./doctor.sh rekt-full
```

Then open the portal and select the **Dependency** or **Modernization Intelligence** tab.

The scan-run selector filters to a single run. Runs covering two files or fewer are omitted, as these are single-program re-scans that would empty every view without explaining why. When Neo4j is unreachable the selector disables itself with the reason rather than offering an empty dropdown.

---

## Placeholders

These subviews render a labelled empty state. Their endpoints are not part of this feature and ship later; no placeholder numbers are shown, since a plausible-looking figure on a decision surface is worse than an obvious gap.

- Modernization Dashboard
- Application Explorer
- Service Inventory
- Wave Planning
- Capability Mapping

The Runtime subview is no longer wholly a placeholder: it renders the [conversion parity report](conversion-parity-validation.md), while its runtime-telemetry half still has no data source.

---

## Implementation notes

Two constraints are worth knowing before changing this code.

**The scan cache schema is not hand-writable.** `SqliteRektScanCache.EnsureSchema()` compares `PRAGMA user_version` against `StorageSchemaVersion` and drops and recreates `scan_entry` on a mismatch. Always seed through `UpsertAsync`. Rows whose `semantic_invalidation_ver` does not match the current version are skipped silently.

**A vis-network canvas must have a non-growable height.** vis-network sizes itself to its container, so a container that grows to fit its content feeds back into itself. During development this drove the canvas past 50,000px within seconds. `.dashboard-panel` therefore pins `height`, `min-height` and `max-height` together, matching the existing `#dependency-graph` convention.

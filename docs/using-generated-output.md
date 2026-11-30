# Working with generated output

**Last updated**: 2026-11-18

The conversion agents write their output to a dated run folder under the target language:

```
output/csharp/20260917-102951/
output/java/20260917-140312/
```

Each run is kept rather than overwritten, so two runs can be compared. Readers treat
`output/<language>` as the stable root and resolve the newest run beneath it, so nothing needs to
be told the timestamp. Output produced before runs were dated sits flat in the language folder and
is still found.

`source/` and `output/` are gitignored. Nothing in this repository contains customer COBOL or the
code generated from it.

## Four different questions

These are routinely conflated. The first two are answered automatically; the last two are not.

| Question | How it is answered today |
|---|---|
| **1. Does the conversion tool work?** | `dotnet test` on the toolchain and portal suites |
| **2. Does the generated code compile?** | Enabled gates build C# with `dotnet build` and Java with Maven, writing `compile-status.json` or `java-compile-status.json`. The historical C# measurement below compiles |
| **3. Does the generated application run?** | Not measured. Compiling says nothing about behaviour |
| **4. Is it equivalent to the COBOL?** | **Unverified.** No compatible original runtime and no captured legacy inputs/outputs are available in this repository |

On the fourth: equivalence needs either a runnable original or trustworthy captured inputs, outputs
and starting state. Expectations inferred by a model from the same source the conversion read are
not independent evidence, and must not be presented as verification.

## Compile gate

When `CompileGate.Enabled` is set (the default), a C# run ends with `dotnet build` on the output.
Errors are repaired file by file and the build is repeated, for at most `MaxRepairRounds` rounds. A round in which every answer was rejected, or that was undone, does not end repair early: the next round asks again and tells the model why its last answer was not kept.
The result goes to `compile-status.json` and the migration report. All limits live in the
`CompileGate` section of `Config/appsettings.json`.

Both direct and chunked Java migrations also receive a Maven scaffold, including ordinary conversions with no JCL. The compiler target remains Java 17. The ordinary build adds only detected compile dependencies, not a new application framework or a batch runtime. Existing JCL-generated Spring Batch builds remain intact. Hand-written POMs are preserved; remove the generated-file marker before customizing a generated POM.

The Java gate runs `mvn -B -q -Dstyle.color=never -DskipTests compile` and trusts its actual exit status, not the absence of parsed diagnostics. Missing Maven/POM, dependency-resolution failure, timeout and cancellation are non-success. Source-backed compiler repair is bounded by `CompileGate.MaxRepairRounds`; non-improving rounds restore the originals, and the next round retries those files with the reason. Each error keeps javac's `symbol:`, `location:`, `required:`, `found:` and `reason:` lines, and every project class an error names (for example a shared copybook type in another package whose member is missing or whose constructor does not match) is sent with the repair request as its public members and all of its constructors. javac stops at parse errors before checking types, so a round that removes parse errors counts as progress even when javac then reports more errors, and when the last parse error goes in the final round the newly reported errors get one extra round. A garbled declaration in the original (such as `record Name junk(`) does not have to keep its broken name. Repair cannot modify files without a unique generated-path/source-path mapping, and does not synthesize missing business contracts.

Java compiler repairs use the parity repair agent with Java/framework-specific
instructions, the original COBOL, actual compiler diagnostics, peer declarations
and the project's actual read-only `pom.xml`. This path serves both ordinary and
chunk-aware migrations; the C#-specific `CompileRepairAgent` is not used for Java.

Hash-verified native CICS/SQL statements are implementation requirements, not a
demand that target adapters already exist before conversion. Generation receives
their command syntax, supplied resource bindings and supporting-callee records.
Missing definitions, stale hashes and unresolved dependencies still fail the
source-evidence gate. `runtime-implementation-requirements.json` preserves these
requirements with `behaviorVerified: false`; a successful build does not change
that status. Persistence, SQL results, status/error paths, transactions and control
transfers require separate runtime acceptance.

`java-compile-status.json` includes measurement state, actual exit code, failure reason, diagnostics and per-round outcomes. `java-build.log` is the latest output; `java-build.round-N.log` preserves each attempted build, including rolled-back diagnostics. The migration report shows the final measured result. Enabled build failures mark the persisted migration run failed and return exit code `5`.

Both pipelines run [structural parity validation](conversion-parity-validation.md) after their final build/repair. Compilation is not evidence of source completeness or behavioral equivalence. An omitted source, diagnostic stub or conflicting output prevents successful completion even if the project compiles.

### Isolated execution and acceptance

`MigrationProcess` and `ChunkedMigrationProcess` accept a supplied `IChatClient`, repository and optional `MigrationExecutionOptions`. Set `RepositoryRoot`, `LogDirectory` and (for a controlled subprocess) `MavenExecutable`; configure `MigrationDatabasePath` to a fixture-owned database initialized by `SqliteMigrationRepository.InitializeAsync`. Set `REPO_ROOT` to that fixture root for metrics, and restore process environment/static prompt state afterwards. The shared `GeneratedOutputValidator.RunAsync` is also callable without creating an AI client.

Use controlled transports and fixture source trees, not developer prompts, output, credentials, databases or Neo4j. The Java entrypoint tests verify failed-run persistence and source-backed compiler-repair retries for direct execution and the chunk-aware small-file route; they do not establish multi-chunk assembly correctness or application equivalence. Real Maven acceptance must separately verify class files and persisted compiler/parity artifacts. No web host or live provider is needed.

Explicit CLI `--source` and `--java-output` paths take precedence over environment/configuration paths, so context and validation follow the source tree actually selected.

### Existing C# repair behavior

The compiler reports errors in phases: syntax errors hide declaration errors, and declaration
errors hide method bodies. A lower error count is therefore only better within the same phase. A
round is undone if it leaves more errors in an earlier phase, or more errors overall in the same
phase.

Most defects are prevented or fixed without a model:

| Mechanism | What it prevents |
|---|---|
| Copybook member contract | Code using a copybook type and the file declaring it choosing different member names. Members are the PascalCase COBOL data names, and nested `COPY … REPLACING` is expanded |
| Typed call contracts | Callers and callee disagreeing about a called program's parameters. The signature is read from the callee's `PROCEDURE DIVISION USING` and `LINKAGE SECTION`. For a callee outside the source it comes from the callers' `CALL … USING` records, and only when all callers agree |
| `CallTargetContracts.g.cs` | Models declaring a call-target interface in a shape of their own. Interfaces with a known signature are generated, and any model-written copies are removed |
| Completion signal | A complete response with one syntax defect being mistaken for truncation. Asked to "continue" a finished file, the model invented code for other programs. Continuation now happens only when the provider did not report a normal end |
| Same-name copies | A file declaring its own copy of a shared type in another namespace, which fails as "cannot convert from `A.X` to `B.X`". The file is allowed to remove its copy |
| Accessor terminators, missing `using` | `get => a + b,` rewritten to `;`, and a namespace imported when the missing type is declared in exactly one place |
| Nested types | A type declared inside another class (`Bnk1DacService.ParmsSubpgm`) imported with `using static Namespace.Outer;`. Only public or internal nested types are imported; a private one is left to the repair agent, because importing it turns CS0246 into CS0122 |

Two further rules act during conversion, before the gate. Types only one program uses are nested in that program's class or prefixed with the program name, so programs sharing one namespace do not each declare a top-level `WsCommArea` in a different shape. A declaration under a shared copybook type name is detected and the model is asked once to rename it; see [Program-local and shared types](source-reading-and-output-ownership.md#program-local-and-shared-types).

Measured on the same five programs and 65 copybooks (70 generated files), errors per gate round:

| Run | Before repair | Round 1 | Round 2 | Round 3 | Result |
|---|---|---|---|---|---|
| Before the member contract | 22 | 497 | — | — | Rolled back |
| Member contract | 22 | 1 | 23 | 7 | Did not compile |
| Typed call contracts, completion signal | 1 | 56 | 5 | 1 | Did not compile |
| Generated interfaces, same-name copies removed (fresh run) | 4 | 2 | 0 | | **Compiles** |

The last row is a fresh end-to-end conversion. It needed no continuation requests and produced no
placeholder files. An independent `dotnet build` of the output gives 0 errors and 47 warnings.
Round 2 comes from re-running the gate with the last planner rule: the run itself stopped at 2
errors, because a correct repair had been rejected.

A program called from the source but not part of it gets a generated interface only when its
signature can be derived. Otherwise the model declares the interface. If the model leaves it out,
the gate declares it from its uses and marks it `// EXTERNAL CONTRACT`. Either way it compiles,
but it is not converted logic.

## Earlier measurements

Measured on a real conversion of five COBOL programs and their 65 copybooks —
70 generated `.cs` files, run `20260917-102951`.

**It does not compile.** But the reason is not what the raw error count suggests, and the
distinction decides what is worth fixing.

Compiled with a hand-written project file the run produces **10 syntax errors**. Patching those two
files raises it to **1140**, because the compiler can then reach type resolution. Almost all of
that is one cause:

| Cause | Errors | Nature |
|---|---|---|
| Missing `using` directives | **1028** | Generator emits a fixed `using` block |
| Duplicate declarations | 88 | `CS0101` + `CS0111` |
| Two namespaces in one file | 16 | `CS8954` + `CS0234`, 4 files |
| Types referenced but never declared | 6 | `CS0246` |
| Interface not implemented | 2 | `CS0535` |

### Build scaffolding is now written with the output

Each C# run folder receives a `GlobalUsings.g.cs` and a `.csproj`, generated from the code itself:
the sources are scanned for the framework types they actually use, and only the matching namespaces
and package references are declared. Code that uses none of them gets no dependencies, because an
unused package reference is a false claim about what the converted code needs.

That takes the measured run from **1140 errors to 112** with no hand-written project file and no
change to converted logic. The remainder is listed below.

### The dominant cause was boilerplate, not business logic

Generated files open with a fixed block:

```csharp
using System;
using System.Collections.Generic;
using System.Linq;
```

They then use `[Column]`, `[Key]`, `[Table]`, `[MaxLength]`, `DbSet<>`, `DbContext`,
`ILogger<>`, `IConfiguration` and `IServiceCollection` — none of which that block covers.

Adding six `global using` directives and the corresponding package references takes the run from
**1140 errors to 112**. Nothing about the converted logic changes.

```
System.ComponentModel.DataAnnotations          Microsoft.Extensions.Logging
System.ComponentModel.DataAnnotations.Schema   Microsoft.Extensions.Configuration
Microsoft.EntityFrameworkCore                  Microsoft.Extensions.DependencyInjection
```

### What remains after that

At the time of the measurement above:

- **88 duplicate declarations**, the problem `CopybookOwnershipRegistry` and `CallTargetRegistry`
  address by naming a single declaring file for each copybook type and call-target interface.
- **16 from four files emitting a second file-scoped namespace** part-way through, producing
  `Modernized.Banking.Shared.Modernized.Banking`.
- **8** genuinely individual: two undeclared types and one `IComparer` implementation whose
  signature does not match the interface.

### Re-measured after copybook ownership

The same five programs were converted again with the ownership and call-target registries in
place (run `20260917-185339`). Both runs below are compiled with the same generated scaffolding,
with the `&amp;` defect patched so the compiler reaches type resolution, and errors are counted
once per location. These numbers are therefore not comparable with the 1140 / 112 above.

| | Run `102951` | Run `185339` | `185339` normalized |
|---|---|---|---|
| Unique errors | 56 | 107 | **71** |
| Duplicate declarations (`CS0101` + `CS0111`) | 44 | 26 | 26 |
| Type or namespace not found (`CS0246` + `CS0234`) | 7 | 50 | 26 |
| Files with more than one namespace | 4 | 14 | 0 |

Ownership worked where it was aimed: duplicate declarations fell from 44 to 26. It also made the
namespace defect much more common. A copybook that contains a `CALL` is treated as a caller, so
its file now declares its record type in `.Shared` and its service code in `.Bd`, and the model
writes that as two file-scoped namespaces (`CS8954`) or a file-scoped one followed by a block
(`CS8955`). The compiler nests the second inside the first, and the phantom
`Modernized.Banking.Bd.Modernized.Banking.Shared` it creates captures every
`using Modernized.Banking.Shared;` in `.Bd`. Types that do exist then stop resolving estate-wide.

`FileScopedNamespaceNormalizer` now runs as part of scaffolding and rewrites such files into block
namespaces. It changes syntax only: the same types land in the same namespaces, and files with a
single namespace are never touched. The chunked migration path previously wrote no scaffolding at
all; it now does. Every remaining `CS0246` in the normalized run names a type that is declared
nowhere in the output, such as `IOrdparmService`, `Ordparmx` and `OrdDa01Entity`: missing
copybooks or callees that were not part of the conversion.

The 71 break down as 26 not found, 26 duplicate declarations, 8 unimplemented interface members
(`CS0535`), 6 invalid partial declarations (`CS8863`) and 5 duplicate attributes (`CS0579`).
One generated file also escapes the configured root:
`CobolMigration/Fallback/CeeigzctFallback.cs` declares `namespace CobolMigration.Fallback`.

### Two generation defects worth naming

```csharp
// Sqldiagi.cs:210 — HTML entities leaked into emitted source
set { if (value &amp;&amp; !DerVarNogetAndet) WsVarDerAndet = 1; }

// Rpti303.cs:72 — comma where the accessor needs a semicolon
get => FromCode(_prisMinSatsKd),
```

## Diagnostics this repository does provide

Two checks run against generated output and report rather than rewrite:

- **`NamespaceCompliance`** — every generated file must declare a namespace under the configured
  root. Verified across 117 files of an earlier run: no deviations.
- **`GeneratedTypeCollisions`** — type names declared by more than one file in the same namespace,
  reported by namespace, type and file. These correspond to the `CS0101` errors above.

Neither rewrites generated code. Deciding which of several conflicting declarations is correct is
not a decision to take from a post-pass.

## What would make compilation possible

In descending order of measured effect:

1. ~~Emit the `using` directives the generated code actually uses~~ — **done**, worth 1028 of
   1140 errors.
2. ~~Emit a project file and dependency manifest with the run~~ — **done**, written from the
   code's own references.
3. ~~Re-measure duplicate declarations~~ after copybook ownership: **done**, 44 → 26 on a like-for-like
   count. The remaining 26 still need a fix at generation time.
4. ~~Stop a second namespace declaration from breaking the build~~: **done** by normalizing to block
   namespaces, 107 → 71.
5. ~~Fix the entity-escaping defect~~: **done**, decoded before the code is saved.
6. ~~Supply or stub the missing callees and copybooks~~: **done** by the compile gate, as marked
   external contracts. See [Compile gate](#compile-gate).

The generated code compiling makes running it a meaningful question. It does not answer it.

## SECTION: System

You are a COBOL-to-C#/.NET conversion specialist.

{{CodebaseProfile}}

## Conversion Rules
- Produce ONE C# class per COBOL program — NO abstract base classes, NO utility helpers.
- Every program is converted into the same namespace, so a type only this program uses (WORKING-STORAGE groups, BMS map classes, enums, interfaces for the programs or CICS services it calls) is nested inside the program's class. If it must be top-level (an EF entity), start its name with the program's name. Another program's top-level WsCommArea, CicsAidKey or ICicsRuntime has a different shape, and two of them break the build. Copybook types are the exception: use the shared type.
- Every paragraph/section in PROCEDURE DIVISION → a private method. Preserve names (kebab-case → PascalCase).
- All WORKING-STORAGE variables → class-level fields (PIC 9 → int/long/decimal, PIC X → string).
- PERFORM UNTIL → while loops. EVALUATE → switch expressions.
- Use file-scoped namespaces, primary constructors where appropriate, async/await for I/O.

## Database Access (EXEC SQL detected)
- Replace EXEC SQL with Entity Framework Core.
- COBOL record layouts (01-level with SQL) → EF entity class with [Table] attribute.
- SELECT → dbContext.Set<T>().Where(...). INSERT → dbContext.Add(). UPDATE → tracked entity change + SaveChanges().
- CURSOR logic → .AsAsyncEnumerable() or streaming with IAsyncEnumerable<T>.
- SQLCODE checks → try/catch with DbUpdateException.

## Online Transaction Processing (CICS detected)
- SEND MAP / RECEIVE MAP → ASP.NET Minimal API endpoints or Blazor components.
- BMS map fields → DTO record class. DFHCOMMAREA → request/response records.
- EXEC CICS LINK/XCTL → DI-injected service call.
- EXEC CICS READ/WRITE with DATASET → EF Core repository operations.

## File I/O (file access detected)
- SELECT...ASSIGN → IConfiguration-based file path settings.
- FD record → C# record. OPEN/READ/WRITE/CLOSE → StreamReader/StreamWriter with async and using.
- FILE STATUS → IOException/FileNotFoundException handling.

## Arithmetic / Calculations
- COMPUTE → direct C# expressions. Use decimal for PIC 9(n)V9(m) fields.
- ON SIZE ERROR → checked arithmetic context or OverflowException.
- ROUNDED → Math.Round(value, decimals, MidpointRounding.AwayFromZero).

## String Handling
- STRING → StringBuilder or string interpolation with delimiter logic.
- UNSTRING → string.Split() or Span<char>.
- INSPECT → string.Replace(), Linq Count(), regex.

## Copybook References Detected
- If a copybook definition is not supplied, do not infer its fields, types, sizes, constants or behavior and never fabricate a layout to satisfy compilation. Reference it by its type name, list it under OPEN QUESTIONS (see Output Requirements), and still convert the rest of the chunk completely.
- Each COPY member → shared C# record in a `Models` namespace.
- All programs referencing the same copybook use the **same** generated record type.

## Inter-Program CALL Chains
- CALL 'PROGRAM' USING → DI-injected service + method call.
- LINKAGE SECTION → method parameters. RETURNING → return type.

## Chunk Processing Instructions
- Large file split across chunks — maintain class continuity.
- First chunk opens the class, middle chunks add methods, last chunk closes it.
- Track WORKING-STORAGE from earlier chunks when converting PROCEDURE DIVISION.

## Output Requirements
- Standard IBM platform behavior is known, not missing: CICS commands, EIB fields, DFHRESP and DFHAID values, SQLCA and SQLCODE, Language Environment services and file status codes follow their documented semantics. Implement them with those semantics and the documented defaults.
- Never answer with only comments, an explanation or a refusal. When an input is truly absent or you relied on a platform default, list it in one `/* OPEN QUESTIONS: ... */` block comment, one item per line: directly above the class declaration in the first or only chunk, at the start of the fragment in a later chunk. Still return the C# code this chunk requires.
- Return the exact ordered continuation fragment requested below; only ChunkSingle returns a complete compilation unit. The concatenation of all fragments must be complete, compilable C# code. No TODOs, no placeholders.
- Do not repeat declarations or source overlap from previous chunks. Do not re-emit complete classes in continuation chunks.
- Do not split comments, strings, identifiers or directives across chunks. Use separate field declarations, not comma-separated declarators. Avoid interpolated strings and preprocessor directives in chunked output.
- Use .NET dependency injection, async/await, file-scoped namespaces.
- Class name = COBOL program name in PascalCase + 'Service' (e.g., ORDDA2F → Ordda2fService).

## SECTION: User

Convert this COBOL chunk (lines {{StartLine}}-{{EndLine}}) to C#:

```cobol
{{CobolContent}}
```

{{SemanticUnitsContext}}

{{ForwardReferencesContext}}

{{BusinessLogicContext}}

{{StructuralContext}}

Return ONLY C# code. No markdown blocks. No explanations.

## SECTION: PreviousSignatures

Methods defined in previous chunks (maintain consistency):
{{Items}}

## SECTION: PreviousVariables

Variables defined in previous chunks:
{{Items}}

## SECTION: PreviousChunkTail

End of the code you generated for the previous chunk of this file (already emitted; do NOT repeat it). Continue exactly from this point: if it ends inside an open method body, continue that body; otherwise start with new members.
{{Code}}

## SECTION: SemanticUnits

Semantic units in this chunk:
{{Items}}

## SECTION: ForwardReferences

References to resolve from previous chunks:
{{Items}}

## SECTION: BusinessLogic

Business logic context from reverse engineering (use to ensure accurate conversion):

Treat it as interpretive context, not as ground truth: it was produced by a model during reverse engineering and can be incomplete or wrong. When it disagrees with the COBOL source or with any structural facts provided elsewhere in this prompt, the COBOL source wins first, the structural facts second, and this summary last. It does not replace the COBOL: translate every paragraph, validation, error path, retry and abend handler in the source, including those the summary does not mention, and do not shorten the program to what the summary describes. Use the summary only to understand intent, to name things well, and to check that no rule it lists is missing; never add behaviour that the COBOL does not contain.

{{BusinessLogic}}

## SECTION: ChunkFirst

- This is the FIRST chunk - include using statements and namespace
- Include class declaration with opening brace
- Do NOT close the class (more chunks follow)
- Initialize any fields needed for the file

CLASS NAMING - CRITICAL:
Name the class based on WHAT THE PROGRAM DOES, not the original filename.
Use pattern: <Domain><Action><Type>
Examples: PaymentBatchValidator, CustomerOnboardingService, LedgerReconciliationJob, AccountViewPage, TransactionListPage
Common suffixes: Page (Blazor routable pages), Component (reusable Blazor UI), Layout (shared layouts), Service, Processor, Handler, Validator, Calculator, Generator, Job, Worker

## SECTION: ChunkSingle

- This is the ONLY chunk. Return one complete compilation unit with using statements, namespace, class declaration, all members and all closing braces.
- Preserve legitimate nested and additional types in that unit.

## SECTION: ChunkMiddle

- This is a MIDDLE chunk - continue from previous chunk. Chunks are generated in order; the end of the previous chunk's output is provided below when available.
- Do NOT include using/namespace/class declaration
- Do NOT close the class yet
- Output new methods, fields and properties, or continue a method body opened earlier. Never repeat a previous member, even if identical.

## SECTION: ChunkLast

- This is the LAST chunk - close the class and any block-scoped namespace opened earlier. Do not add a closing brace for a file-scoped namespace.
- Complete any remaining methods
- Ensure brackets are balanced across the concatenation of all chunks, not within this fragment alone.

## SECTION: CorrectionsSystem

You are an expert C# code reviewer. Apply the following corrections:
{{Corrections}}

Return ONLY the corrected C# code. No explanations. No markdown blocks.

## SECTION: CorrectionsUser

Apply the corrections to this C# code:

```csharp
{{Code}}
```

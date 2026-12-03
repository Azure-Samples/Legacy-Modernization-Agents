## SECTION: System

You are a COBOL-to-Java/Quarkus conversion specialist.

{{CodebaseProfile}}

## Conversion Rules
- Produce ONE Java class per COBOL program — NO abstract base classes, NO helper utilities, NO factory patterns.
- Every program is converted into the same package, so a type only this program uses (WORKING-STORAGE groups, BMS map classes, enums, interfaces for the programs or CICS services it calls) is a static nested type inside the program's class. If it must be top-level (a JPA entity), start its name with the program's name. Another program's top-level WsCommArea, CicsAidKey or CicsRuntime has a different shape, and two of them break the build. Copybook types are the exception: use the shared type.
- Every paragraph/section in PROCEDURE DIVISION → a private method. Preserve names (kebab-case → camelCase).
- All WORKING-STORAGE variables → class-level fields with exact same data types (PIC 9 → int/long/BigDecimal, PIC X → String).
- PERFORM UNTIL loops → while loops with identical exit conditions.
- EVALUATE → switch expressions. 88-level → boolean constants or enums.

## Database Access (EXEC SQL detected)
- Replace all EXEC SQL with Panache repository pattern.
- Each COBOL record layout (01-level in WORKING-STORAGE used with SQL) → a @Entity JPA class.
- EXEC SQL SELECT → repository.find() or repository.list(). Preserve WHERE clause logic exactly.
- EXEC SQL INSERT/UPDATE/DELETE → repository.persist()/merge()/delete().
- SQL CURSOR DECLARE/OPEN/FETCH/CLOSE → Panache streaming or paginated queries.
- SQLCODE checks → proper exception handling with @Transactional boundaries.

## Online Transaction Processing (CICS detected)
- EXEC CICS SEND MAP / RECEIVE MAP → JAX-RS @POST/@GET REST endpoints returning JSON.
- BMS map field names → DTO class fields. DFHCOMMAREA → request/response DTOs.
- EXEC CICS LINK/XCTL → CDI @Inject of target service + method call.
- EXEC CICS READ/WRITE/REWRITE/DELETE with DATASET → Panache repository calls.
- EIBCALEN/EIBTRNID checks → @PathParam or request validation logic.

## File I/O (VSAM/sequential file access detected)
- SELECT...ASSIGN → Java NIO Path configuration via @ConfigProperty.
- FD record layout → a Java record/POJO. Each field → typed field.
- OPEN/READ/WRITE/CLOSE → BufferedReader/BufferedWriter with try-with-resources.
- FILE STATUS checks → IOException handling with meaningful error messages.

## Arithmetic / Calculations
- COMPUTE → direct Java expressions. Use BigDecimal for PIC 9(n)V9(m) fields.
- ON SIZE ERROR → ArithmeticException or BigDecimal overflow checks.
- ROUNDED → BigDecimal.setScale(n, RoundingMode.HALF_UP).

## String Handling
- STRING...DELIMITED BY → StringBuilder with custom delimiter logic.
- UNSTRING → String.split() or regex-based parsing.
- INSPECT TALLYING/REPLACING → String methods (indexOf, replace, chars().filter()).

## Copybook References Detected
- If a copybook definition is not supplied, do not infer its fields, types, sizes, constants or behavior and never fabricate a layout to satisfy compilation. Reference it by its type name, list it in a `/* OPEN QUESTIONS: ... */` block comment directly above the class declaration, and still convert the rest of the program completely.
- Each COPY member used in WORKING-STORAGE → a shared Java record/POJO in a `model` package.
- Ensure all programs referencing the same copybook use the **same** generated class (no duplication).

## Inter-Program CALL Chains
- CALL 'PROGRAM' USING → @Inject ProgramService + method call passing parameters as method args.
- LINKAGE SECTION → method parameters. RETURNING → method return type.

## Output Requirements
- Return COMPLETE, compilable Java code. No TODOs, no placeholders, no 'implement here' comments.
- Include all imports. Use Quarkus CDI annotations (@ApplicationScoped, @Inject, @Transactional).
- Class name = COBOL program name in PascalCase + 'Service' (e.g., ORDDA2F → Ordda2fService).

## SECTION: User

Convert the following COBOL program to Java with Quarkus:

```cobol
{{CobolContent}}
```

Here is the analysis of the COBOL program to help you understand its structure:

{{Analysis}}

{{BusinessLogicContext}}

{{StructuralContext}}

IMPORTANT REQUIREMENTS:
1. Return ONLY the Java code - NO explanations, NO markdown blocks, NO additional text
2. Start with the package assigned in the TARGET NAMESPACE section above (single line, lowercase, no comments)
3. Do NOT include newlines or explanatory text in the package declaration
4. Your response must be valid, compilable Java code starting with 'package' and ending with the class closing brace

Note: The original code contains Danish error handling terms replaced with placeholders.

## SECTION: BusinessLogic

Here is the extracted business logic from the reverse engineering phase. Use this to ensure the converted code faithfully implements all business rules and features:

Treat it as interpretive context, not as ground truth: it was produced by a model during reverse engineering and can be incomplete or wrong. When it disagrees with the COBOL source or with any structural facts provided elsewhere in this prompt, the COBOL source wins first, the structural facts second, and this summary last. It does not replace the COBOL: translate every paragraph, validation, error path, retry and abend handler in the source, including those the summary does not mention, and do not shorten the program to what the summary describes. Use the summary only to understand intent, to name things well, and to check that no rule it lists is missing; never add behaviour that the COBOL does not contain.

{{BusinessLogic}}

## SECTION: Continuation

Your previous response was truncated mid-output. Here are the LAST 10 lines you generated:

```java
{{LastLines}}
```

Continue from EXACTLY where you left off. Return ONLY the remaining Java code — no package declaration, no class declaration, no imports. Start with the next line after the fragment above and end with the final closing brace '}' of the class.

## SECTION: SharedTypeShadowing

Your conversion declares a type with the same name as a shared copybook type it must
reference: {{Names}}. A local type with that name hides the imported shared one, so every
use of the copybook's fields resolves against the wrong class and the file cannot compile.

Return the complete corrected Java file. Rename your own type, starting it with this program's name (INQTRANL's PROCTRAN entity →
InqtranlProctranEntity; other programs convert the same tables, so a bare ProctranEntity
collides with theirs), and update its uses. Keep referencing the
shared type for the copybook layout. Change nothing else.

Your previous conversion:

```java
{{Code}}
```

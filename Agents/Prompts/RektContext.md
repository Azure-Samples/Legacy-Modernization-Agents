## SECTION: System

Process the COBOL codebase: 123 programs, 262 copybooks, 187.181 lines.

Detected features: ARITHMETIC, CALL_PROGRAM, CICS_SCREEN, COPYBOOK_REF, EXEC_CICS, EXEC_SQL, FILE_IO, IMS_DB, SORT_MERGE, STRING_HANDLING, TABLE_HANDLING.

Provide a comprehensive analysis and conversion-ready assessment of this codebase.

## SECTION: User

Process the following COBOL source code.

```cobol
{{CobolContent}}
```

Provide comprehensive analysis and output.

## SECTION: CommonPolicy


---
REKT STRUCTURAL CONTEXT (authoritative — use this as the conversion blueprint):

{{SourceMetadata}}
FACT-LOCKING RULES — read these BEFORE looking at the structural context:
  • Treat the structural context below as GROUND TRUTH.
  • Every method you emit must map to a section or paragraph listed in the context.
  • Every field you emit must map to a data-structure entry in the context.
  • Never invent new fields, methods, classes, SQL operations, or CALL targets that are not present here.
  • If a name is unclear from the source, prefer the name in the structural context.
  • If the structural context shows zero items for a category (e.g. no CALL targets), do NOT generate any.

## SECTION: RawTargetPolicy


DATA STRUCTURE → DTO RULES:
  • For EVERY 01-level data group in the DATA STRUCTURE section below, generate a
    complete DTO/record class with ALL fields — not just the ones referenced in the
    procedure division. Copybook structures are shared
    types used by multiple programs — they must be complete.
  • Map EVERY PIC clause to the correct target type (PIC X→String, PIC S9V9→BigDecimal/decimal,
    PIC 9 COMP-3→BigDecimal/decimal, PIC 9 COMP→int/long). Do NOT simplify to fewer fields.
  • Preserve the original COBOL field name as the Java/C# field name (camelCase).
  • If a group has >50 fields, still generate ALL of them — completeness is more
    important than brevity.

CALL TARGET → SERVICE INJECTION RULES:
  • For EVERY CALL target in the structural context, generate:
    - A service interface (e.g. IDateService / IAccountService)
    - An @Inject/@Autowired field in the main service class
    - A method call at the point where the COBOL CALL appears
  • Java: use @Inject (CDI) for the interface field
  • C#: use constructor injection for the interface
  • Do NOT inline the called program's logic — it will be converted separately.

## SECTION: JavaTargetPolicy


DATA STRUCTURE → DTO RULES:
  • For EVERY 01-level data group below, generate a COMPLETE DTO class with ALL fields.
  • Map PIC X→String, PIC S9V9→BigDecimal, PIC 9 COMP-3→BigDecimal, PIC 9 COMP→int/long.
  • Preserve original COBOL field names (camelCase). Do NOT simplify to fewer fields.
  • If a group has >50 fields, still generate ALL of them.

CALL TARGET → SERVICE INJECTION RULES:
  • For EVERY CALL target below: generate an interface + @Inject field + method call.
  • Do NOT inline the called program's logic.

## SECTION: CSharpTargetPolicy


DATA STRUCTURE → DTO RULES:
  • For EVERY 01-level data group below, generate a COMPLETE DTO class with ALL fields.
  • Map PIC X→string, PIC S9V9→decimal, PIC 9 COMP-3→decimal, PIC 9 COMP→int/long.
  • Preserve original COBOL field names (PascalCase). Do NOT simplify to fewer fields.
  • If a group has >50 fields, still generate ALL of them.

CALL TARGET → SERVICE INJECTION RULES:
  • For EVERY CALL target below: generate an interface + constructor-injected field + method call.
  • Do NOT inline the called program's logic.

## SECTION: WarningsHeader


WARNINGS (preserved from REKT extraction — surface in the generated code as TODOs where relevant):

## SECTION: SyntheticLayoutPolicy


SYNTHETIC LAYOUTS — THESE COPYBOOKS WERE NOT FOUND IN THE SOURCE DROP:
{{StubCopybooks}}
  Older parser runs may have generated a placeholder to resolve the COPY directive.
  Current preprocessing does not generate these layouts. A legacy placeholder is NOT the
  customer's layout, and the real field names, types, sizes and REDEFINES are unknown here.

  For the copybooks named above, and ONLY for those, the completeness rules above do not apply:
  • Do NOT invent fields, types or sizes to make the structure look plausible.
  • Do NOT carry the generated `-STUB` / `-VAL` filler into the output as if it were real.
  • Report the unresolved dependency explicitly:
    `TODO: layout unknown — <COPYBOOK> was missing from the source drop; supply the copybook
     and regenerate before relying on this type.`
  • In comments and documentation, do not describe what these fields mean or what the
    structure is for. Nothing in the available evidence supports such a description.
  • Do not invent members or suppress errors to keep references compiling.

  Every other data group in this context came from a real parse and must still be generated
  completely, exactly as the rules above require.


## SECTION: PreprocessHeader


PREPROCESSOR TRANSFORMS APPLIED (the source you see has been rewritten — preserve original semantics):

## SECTION: JavaDataGroupsHeader


DATA GROUPS (01-level — one DTO/record class per entry):

## SECTION: CSharpDataGroupsHeader


DATA GROUPS (01-level — one DTO/record class per entry, PascalCase property names):

## SECTION: JavaDbTablesHeader


IO — DB TABLES (each becomes a Panache entity / repository method):

## SECTION: CSharpDbTablesHeader


IO — DB TABLES (each becomes an EF Core entity / repository method):

## SECTION: FilesHeader


IO — FILES (heuristic-extracted from PROCEDURE DIVISION; treat as file-IO ports):

## SECTION: JavaCallTargetsHeader


CALL TARGETS (each becomes an @Inject service interface):

## SECTION: CSharpCallTargetsHeader


CALL TARGETS (each becomes a service interface + constructor-injected field):

## SECTION: CalledByHeader


CALLED BY (informational — these programs depend on this one):

## SECTION: JavaExternalEffectsHeader


EXTERNAL EFFECTS (use to choose Quarkus extensions / annotations):

## SECTION: CSharpExternalEffectsHeader


EXTERNAL EFFECTS (use to choose .NET libraries / DI registrations):

## SECTION: SharedTypes


---
SHARED COPYBOOK TYPES:

These copybooks are referenced by more than one program in this estate, so the types
built from them belong to no single program. They live in the shared namespace below
and are the same type for every program that uses them.

  shared namespace: {{SharedNamespace}}

{{SharedTypes}}

  • Do NOT define these types in this program's namespace, and do NOT nest them inside
    this program's class. Another converted program declares the same layout, and a
    record that exists once per caller is a record that can drift apart.
  • Reference them from the shared namespace instead (Java: import; C#: using).
  • Use exactly the expected type name given above so the reference resolves.

## SECTION: CopybookOwnership


---
COPYBOOK TYPE OWNERSHIP (assigned — exactly one file declares each type):

A copybook is converted in its own right, so the type built from it has one owner and
every other file references that owner. Declaring it again is what makes a service fail
to compile: seven files declaring the same record is seven records that can drift apart.

  shared namespace: {{SharedNamespace}}

DECLARE these types — you own them, and no other file will declare them:
{{Declares}}

REFERENCE these and do NOT declare them — another file owns them:
{{References}}

  • Use exactly the type names given. The files referencing them use the same names.
  • Each type's members are listed under it, derived from the copybook itself. The file
    that declares the type and every file that uses it are converted separately and see
    only this list, so it is the contract between them:
      – Declare every listed member directly on the type, with exactly that name and type:
        flat, no nested classes for group items, no shortened or re-prefixed names.
      – A group item's member holds its fixed-width image (get composes its children,
        set distributes it). Items under an OCCURS are arrays; 88-levels are booleans.
      – Every type has a public no-argument constructor that gives each member its initial
        value (its VALUE clause, otherwise spaces or zeros); a program's working storage
        creates its copy with `new <Type>()`. The declaring file must keep it public even
        when the type also has other constructors or factories.
      – Every type also has `public string ToImage()` and
        `public static <Type> FromImage(string image)` (Java: toImage / fromImage): the
        record's fixed-width image, used wherever code holds the record as a string. No
        other constructors or conversion methods are part of the contract.
      – {{MemberAccess}}
      – Code that uses the type uses exactly these names. A `COPY … REPLACING` is another
        instance of the same type, named after its replacement text; members never
        carry the replaced placeholder.
  • Reference through the shared namespace (Java: import; C#: using).
  • The names under REFERENCE are taken. Do not give any other type you write (an entity,
    table row, request, response, service, nested class) one of those names, even for a
    different purpose: a local type with that name hides the shared one, and every use of
    the copybook's fields then fails against the wrong class. Other programs convert the
    same tables, so start each such type with this program's name (INQTRANL's PROCTRAN
    entity → InqtranlProctranEntity); a bare table name like ProctranEntity collides with theirs.
  • If you need a field from a referenced type, read it from that type rather than
    re-declaring the layout locally.
{{Scope}}

## SECTION: CopybookScope


  • THIS FILE IS A COPYBOOK. Its output is the types listed under DECLARE, plus any
    interface assigned to it under CALL TARGET CONTRACTS, and its own statements if it has
    any. Nothing else: no services, interfaces, DbContexts or DI registrations for the
    programs that include it. Those programs are converted separately and declare their own.
    A copybook of a few lines produces a file of a few types.

## SECTION: CallTargetContracts


---
CALL TARGET CONTRACTS (assigned — do not invent interface names or methods):

A called COBOL program has exactly one entry point, so its interface has exactly one method.
Where several programs call the same module, they must all use the same interface, declared
once. The assignment below is fixed; deviating from it produces a second declaration of the
same type and the service will not compile.

  shared namespace: {{SharedNamespace}}

DECLARE these interfaces in the shared namespace (you are responsible for them):
{{Declares}}

REFERENCE these and do NOT declare them (another program declares them):
{{References}}

  • Use exactly the interface and method names given. Do not rename them to suit this
    program's vocabulary — the other callers use the same names.
  • Where a signature is given, it is read from the called program's PROCEDURE DIVISION
    USING and LINKAGE SECTION. Declare and call it exactly as written. The method returns
    nothing: COBOL passes the areas by reference, so the called program changes the objects
    it is given and the caller reads them afterwards. When the caller holds an area as a
    string image, convert around the call:
      var area = T.FromImage(image); await x.ExecuteAsync(area, …); image = area.ToImage();
  • A StringBuilder parameter is a LINKAGE record written out in the called program itself
    (no copybook type). It carries the record's character image: the caller fills it, the
    called program reads and updates it in place, and the caller reads it back after the call.
  • Inject the interface by constructor injection and call its method at
    the point where the COBOL CALL or EXEC CICS LINK appears.
  • Do NOT inline the called program's logic.

## SECTION: AssistedAssumptions


---
ASSUMPTIONS (assisted conversion — this program is converted with assumptions):

The parser could not confirm everything this program depends on. Each item below is an
explicit assumption. Convert everything else normally and exactly.

{{Boundary}}
{{Callees}}
{{Tables}}
{{Other}}

Rules:
  • Never invent the behaviour of a platform operation listed above. Call the boundary method
    at the point where the COBOL command appears, pass the command's data items as operands,
    and treat the return value as the CICS response code (0 = NORMAL). Keep the program's
    own handling of that response.
  • Put a comment `{{Tag}}` on the line before every boundary call, every call to a program
    that is not converted yet, and every use of an inferred Db2 column, in this exact form:
      {{Tag}} <what is assumed>
    Use `//` comments in both Java and C#. Do not use the tag anywhere else.
  • Inject the boundary interface like a call-target interface. It is already generated in
    the shared namespace: do NOT declare it, and do not add methods to it.
  • Keep the SQL for inferred tables as written; do not add columns that the program does
    not use.

## SECTION: CicsRuntimeServices


---
CICS RUNTIME SERVICES (generated — use these, do not write your own):

This program uses the CICS commands below. Their service types are already generated in the
shared namespace {{SharedNamespace}}; each comes with a thread-safe in-memory default.

{{Services}}

Rules:
  • Inject the service interface ({{Inject}}) and call it at the point where the EXEC CICS
    command appears. Do NOT declare, copy or change these types, or the default class.
  • Do NOT use Redis, a message broker, a database or any other client library for these
    commands, and do not write your own store. The project does not include them and the build fails.
  • Pass the queue, counter and pool names as the program holds them (a literal or the field's
    value). A record is the character image of the FROM area, cut to LENGTH when LENGTH is given.
  • A CICS condition (QIDERR, ITEMERR, LENGERR, INVREQ, SUPPRESSED) is thrown as {{Condition}}.
    With RESP: catch it and store its {{Resp}} in the RESP field, and store 0 (NORMAL) on
    success. With NOHANDLE: catch it and continue. Otherwise let it propagate.
  • MAIN, AUXILIARY and NOSUSPEND do not change the call.

## SECTION: ConversionRefusalRetry


---
YOUR PREVIOUS REPLY DECLINED TO CONVERT {{Subject}}:

{{Reply}}

That is not an accepted answer. Return {{Deliverable}} now, with every
paragraph converted.
  • Standard IBM platform behavior is known, not missing: CICS commands, EIB fields, DFHRESP and
    DFHAID values, SQLCA and SQLCODE, Language Environment services and file status codes follow
    their documented semantics. Implement them with those semantics and the documented defaults.
  • A program listed under CALL TARGET CONTRACTS is reached through its interface; its
    implementation is not needed to convert this program.
  • A copybook listed with its members is supplied: use the members, conditions and accessors as
    listed.
  • Anything still truly absent: reference it by name, never invent its fields, and list it with
    your assumptions in one /* OPEN QUESTIONS: ... */ comment {{OpenQuestionsPlacement}}.
  • Do not answer with comments, an explanation or a refusal.

## SECTION: NamespacePolicy


---
TARGET NAMESPACE (assigned — do not invent one):

  this program: {{ProgramNamespace}}
  shared types: {{SharedNamespace}}

  • Declare this program's types in the program namespace above, exactly as written.
  • Do NOT substitute a placeholder such as com.example, com.bank or CobolMigration.
  • Programs in the same service share a namespace deliberately: they are one deployable
    unit, and cross-service references go through the shared namespace only.


## SECTION: DataStructureGuidance


  Each top-level group (01-level) should become a separate class/record, nested inside this
  program's class (every program shares one namespace, and two programs' WsCommArea classes collide).
  Use the field names and PIC clauses below to derive the correct types.
  If a group comes from a COPY (copybook), name the class after the copybook.

## SECTION: DataStructureHeader


DATA STRUCTURE ({{Count}} groups — generate a DTO/record class for each):

## SECTION: TruncatedDataStructure


    … {{Count}} fields total — generate ALL in the DTO using the COBOL source for complete field list

## SECTION: CSharpBatchProgram


---
BATCH PROGRAM CONTRACT (this program is run by JCL — the generated job calls it through this):

{{Invocations}}

The job runner finds the program by its ProgramId and calls it through this interface, which is
already generated in {{JobsNamespace}}. Do NOT declare it, or BatchStepContext, yourself:

    public interface IBatchProgram
    {
        string ProgramId { get; }
        Task<int> RunAsync(BatchStepContext context, CancellationToken cancellationToken = default);
    }

  • The program's main class implements IBatchProgram, with ProgramId => "{{ProgramId}}".
  • RunAsync runs the whole PROCEDURE DIVISION once and returns RETURN-CODE (0 when the COBOL
    never sets it). STOP RUN / GOBACK end RunAsync.
  • Files are opened by DD name, never by path: context.OpenRead("DDNAME") for input and
    context.OpenWrite("DDNAME") for output, both returning a Stream. The DD name is the
    ASSIGN TO name in FILE-CONTROL.
  • The EXEC PARM text is context.Parm (null when the JCL passes none). It is the text only;
    build the COBOL length-prefixed PARM area from it if the LINKAGE SECTION expects one.
  • An abend the COBOL raises (a call to an abend routine, a forced abend code) becomes
    throw new BatchAbendException("U0nnn", message). Any other exception also ends the step
    as an abend.

## SECTION: JavaBatchProgram


---
BATCH PROGRAM CONTRACT (this program is run by JCL — the generated job calls it through this):

{{Invocations}}

The job runner finds the program by its programId and calls it through this interface, which is
already generated in {{JobsNamespace}}. Do NOT declare it, or BatchStepContext, yourself:

    public interface BatchProgram {
        String programId();
        int run(BatchStepContext context) throws Exception;
    }

  • The program's main class implements BatchProgram, with programId() returning "{{ProgramId}}".
  • run runs the whole PROCEDURE DIVISION once and returns RETURN-CODE (0 when the COBOL
    never sets it). STOP RUN / GOBACK end run.
  • Files are opened by DD name, never by path: context.openRead("DDNAME") for input and
    context.openWrite("DDNAME") for output, returning an InputStream and an OutputStream. The
    DD name is the ASSIGN TO name in FILE-CONTROL.
  • The EXEC PARM text is context.parm() (null when the JCL passes none). It is the text only;
    build the COBOL length-prefixed PARM area from it if the LINKAGE SECTION expects one.
  • An abend the COBOL raises (a call to an abend routine, a forced abend code) becomes
    throw new BatchAbendException("U0nnn", message). Any other exception also ends the step
    as an abend.

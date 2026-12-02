using System.Text.Json.Nodes;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using FluentAssertions;
using Starforge.Cobol.Native;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents.Infrastructure.Rekt;

// Starforge's real native export judged by the real evidence gate with the starforge producer rules.
[Collection(RektEvidenceCollection.Name)]
public sealed class StarforgeEvidenceTests : RektEvidenceFixture
{
    private const string Batch = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               ENVIRONMENT DIVISION.
               INPUT-OUTPUT SECTION.
               FILE-CONTROL.
                   SELECT IN-FILE ASSIGN TO INFILE.
               DATA DIVISION.
               FILE SECTION.
               FD IN-FILE.
               01 IN-REC PIC X(10).
               WORKING-STORAGE SECTION.
               COPY REAL.
               01 WS-TARGET PIC X(8) VALUE 'SUBPROG'.
               PROCEDURE DIVISION.
                   OPEN INPUT IN-FILE.
                   READ IN-FILE AT END CONTINUE END-READ.
                   CLOSE IN-FILE.
                   CALL 'SUBPROG' USING IN-REC.
                   EXEC CICS RETURN END-EXEC.
        """;

    public StarforgeEvidenceTests()
    {
        File.Delete(ExportPath);
        Write("estate/PROG.cbl", Batch + "\n");
        Write("estate/SUBPROG.cbl", "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. SUBPROG.\n"
            + "       PROCEDURE DIVISION.\n           GOBACK.\n");
    }

    private const string SqlProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-ID PIC X(8).
               PROCEDURE DIVISION.
                   EXEC SQL DELETE FROM CONTROL WHERE ID = :WS-ID END-EXEC.
                   GOBACK.
        """;

    private const string SqlCatalog = """
                   EXEC SQL DECLARE CONTROL TABLE
                   ( ID CHAR(8) NOT NULL )
                   END-EXEC.
        """;

    private JsonObject Export(IReadOnlyList<string>? sqlDeclarations = null, IReadOnlyList<string>? cicsDefinitions = null,
        string? profile = null)
    {
        var document = NativeExporter.Export(new NativeExportOptions(ProgramPath, Path.Join(Source, "estate"),
            ProfilePath: profile, CicsDefinitions: cicsDefinitions, SqlDeclarations: sqlDeclarations));
        Save(ExportPath, document);
        return document;
    }

    private JsonObject Gate(string engine = NativeProducer.Starforge, string? sqlDeclarations = null, string? profile = null) =>
        RektEvidence.BuildEvidence(Source, Relative, Output, 0, dependencyProfile: profile, sqlDeclarations: sqlDeclarations,
            engine: engine);

    private static List<string> Problems(JsonObject evidence) => Strings(evidence["unresolvedDiagnostics"]);

    private static JsonObject FirstStatement(JsonObject document, string operation) =>
        Objects(document["dependencyDialectStatements"]).First(item => (string?)item["operation"] == operation);

    [Fact]
    public void RoundTrip_BatchProgram_IsCompleteForEveryDomain()
    {
        var document = Export();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Objects(document["dependencyDialectStatements"]).Select(item => (string?)item["operation"])
            .Should().Equal("OPEN", "READ", "CLOSE", "RETURN");
        var evidence = Gate();

        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!.AsObject().Select(pair => (pair.Key, (string?)pair.Value))
            .Should().OnlyContain(pair => pair.Item2 == "complete");
        Objects(evidence["definitions"]).Select(item => ((string?)item["kind"], (string?)item["name"]))
            .Should().Contain([("COPY", "REAL"), ("CALL", "SUBPROG")]);
    }

    [Fact]
    public void SyntaxRoots_AreSlicesOfTheProgramTheyClaim()
    {
        var read = FirstStatement(Export(), "READ")["syntax"]!.AsObject();
        var range = read["range"]!;

        range["path"]!.GetValue<string>().Should().Be(ProgramPath);
        RektEvidence.SourceSlice(File.ReadAllText(ProgramPath), range["start"]![0]!.GetValue<int>(), range["start"]![1]!.GetValue<int>(),
            range["end"]![0]!.GetValue<int>(), range["end"]![1]!.GetValue<int>())
            .Should().Be("READ IN-FILE");
    }

    [Fact]
    public void TamperedProgramHash_IsRejected()
    {
        var document = Export();
        document["sourceSha256"] = new string('0', 64);
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("native-export-source-unverified:native parser source identity/hash mismatch");
    }

    [Fact]
    public void TamperedRootHash_IsRejected()
    {
        var document = Export();
        FirstStatement(document, "READ")["syntax"]!["textSha256"] = new string('0', 64);
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("starforge-syntax-root-hash-mismatch:FileStatement");
    }

    [Fact]
    public void RootWhoseTokensAreNotInItsSlice_IsRejected()
    {
        var document = Export();
        var syntax = FirstStatement(document, "CLOSE")["syntax"]!.AsObject();
        syntax["children"]!.AsArray().Add(new JsonObject { ["token"] = "DELETE" });
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("starforge-syntax-root-text-mismatch:CloseStatement");
    }

    [Fact]
    public void RootOutsideTheExportedInputs_IsRejected()
    {
        var document = Export();
        var other = Write("estate/OTHER.cbl", File.ReadAllText(ProgramPath));
        FirstStatement(document, "OPEN")["syntax"]!["range"]!["path"] = other;
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("starforge-syntax-root-outside-inputs:OpenStatement");
    }

    [Fact]
    public void StatementWithoutRange_IsRejected()
    {
        var document = Export();
        var syntax = FirstStatement(document, "OPEN")["syntax"]!.AsObject();
        syntax.Remove("range");
        syntax.Remove("textSha256");
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("starforge-syntax-root-unbound:syntax");
    }

    [Fact]
    public void MissingPresenceEvidence_IsRejected()
    {
        var document = Export();
        document["dependencyPresenceEvidence"]!.AsObject().Remove("FILE_IO");
        Save(ExportPath, document);

        var evidence = Gate();

        Problems(evidence).Should().Equal("native-absence-proof-missing:FILE_IO");
        evidence["coverage"]!["FILE_IO"]!.GetValue<string>().Should().Be("partial");
    }

    [Fact]
    public void UnresolvedDynamicCall_IsRejected()
    {
        Write("estate/PROG.cbl", Batch.Replace("CALL 'SUBPROG' USING IN-REC.", "CALL WS-TARGET USING IN-REC.") + "\n");
        var document = Export();

        Strings(document["dependencyDiagnostics"]).Should().Equal("dynamic-call-unsupported:WS-TARGET");
        Problems(Gate()).Should().Contain("dynamic-CALL-target-unresolved");
    }

    [Fact]
    public void UnknownProducer_IsRejected()
    {
        var document = Export();
        document["dependencyProducer"] = "javacc";
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("dependency-export-invalid:unknown-native-producer:javacc");
    }

    [Fact]
    public void StarforgeExportUnderRektEngine_IsRejected()
    {
        Export();

        Problems(Gate(NativeProducer.Rekt)).Should().Contain("dependency-export-invalid:native-producer-mismatch:starforge!=rekt");
    }

    [Fact]
    public void AntlrShapedSyntaxUnderStarforge_IsRejected()
    {
        var document = Export();
        FirstStatement(document, "OPEN")["syntax"] = O("""
            {"rule": "OpenStatementContext", "children": [{"token": "OPEN"}, {"token": "INPUT"}, {"token": "IN-FILE"}]}
            """);
        Save(ExportPath, document);

        Problems(Gate()).Should().Contain("starforge-syntax-root-foreign:syntax");
    }

    [Fact]
    public void SqlRelationBoundToConfiguredCatalog_IsComplete()
    {
        Write("estate/PROG.cbl", SqlProgram + "\n");
        var catalog = Write("sql/CONTROL.cpy", SqlCatalog + "\n");
        var document = Export([catalog]);
        var binding = Objects(FirstStatement(document, "DELETE")["resourceBindings"])
            .Single(item => (string?)item["kind"] == "SQL_RELATION");

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        ((string?)binding["definitionScope"]).Should().Be("explicit-sql-catalog");
        ((string?)binding["sourcePath"]).Should().Be(catalog);
        Problems(Gate(sqlDeclarations: catalog)).Should().BeEmpty();
    }

    private const string DdlJob = """
        //DDL      EXEC PGM=IKJEFT01
        //SYSTSIN  DD *
          RUN PROGRAM(DSNTIAD) PLAN(DSNTIA13)
        /*
        //SYSIN    DD *
          CREATE TABLE <DBID>.control                   -- placeholder schema
                 ( id   CHAR(10) NOT NULL WITH DEFAULT,
                   PRIMARY KEY (id) )
                 IN <DBID>.TS01 ;
        /*
        """;

    [Fact]
    public void SqlRelationBoundToCreateTableInJcl_IsComplete()
    {
        Write("estate/PROG.cbl", SqlProgram + "\n");
        var job = Write("jcl/DDL.jcl", DdlJob + "\n");
        var document = Export([job]);
        var binding = Objects(FirstStatement(document, "DELETE")["resourceBindings"])
            .Single(item => (string?)item["kind"] == "SQL_RELATION");

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        ((string?)binding["sourcePath"]).Should().Be(job);
        var evidence = Gate(sqlDeclarations: job);
        Problems(evidence).Should().BeEmpty();
        Objects(evidence["definitions"]).Should().Contain(item => (string?)item["kind"] == "SQL_DECLARATION" && (string?)item["name"] == "CONTROL");
        evidence.ContainsKey("sqlDeclarationConflicts").Should().BeFalse();
    }

    [Fact]
    public void DeclareTableThatDiffersFromCreateTable_IsUsed_AndTheEvidenceSaysSo()
    {
        Write("estate/PROG.cbl", SqlProgram + "\n");
        var catalog = Write("sql/CONTROL.cpy", SqlCatalog + "\n");
        var job = Write("jcl/DDL.jcl", DdlJob + "\n");
        Export([catalog, job]);

        var evidence = Gate(sqlDeclarations: catalog + Path.PathSeparator + job);

        Problems(evidence).Should().BeEmpty();
        Strings(evidence["sqlDeclarationConflicts"]).Should()
            .Equal("CONTROL: DECLARE TABLE differs from CREATE TABLE at DDL.jcl:6: column ID CHAR(8) vs CHAR(10)");
    }

    private const string SetAndIndicatorProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-ID PIC X(8).
               01 WS-NUM PIC S9(9) COMP.
               01 WS-IND PIC S9(4) COMP.
               PROCEDURE DIVISION.
                   EXEC SQL SELECT ID INTO :WS-ID INDICATOR :WS-IND
                            FROM CONTROL WHERE ID = :WS-ID WITH UR END-EXEC.
                   EXEC SQL SET :WS-NUM = IDENTITY_VAL_LOCAL() END-EXEC.
                   EXEC SQL SET CURRENT DEGREE = 'ANY' END-EXEC.
                   GOBACK.
        """;

    [Fact]
    public void SqlSetAndIndicatorVariables_AreBound_AndComplete()
    {
        Write("estate/PROG.cbl", SetAndIndicatorProgram + "\n");
        var catalog = Write("sql/CONTROL.cpy", SqlCatalog + "\n");
        var document = Export([catalog]);

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Objects(FirstStatement(document, "SELECT")["resourceBindings"])
            .Where(item => (string?)item["kind"] == "SQL_HOST_VARIABLE").Select(item => (string?)item["name"])
            .Should().Equal("WS-ID", "WS-IND");
        Problems(Gate(sqlDeclarations: catalog)).Should().BeEmpty();
    }

    [Fact]
    public void SqlCatalogThatIsNotConfigured_IsRejected()
    {
        Write("estate/PROG.cbl", SqlProgram + "\n");
        Export([Write("sql/CONTROL.cpy", SqlCatalog + "\n")]);

        Problems(Gate()).Should().Equal(
            "native-sql-catalog-unverified:SQL declaration does not match an explicit native catalog input");
    }

    [Fact]
    public void SqlCatalogRootPointingAtAnotherFile_IsRejected()
    {
        Write("estate/PROG.cbl", SqlProgram + "\n");
        var catalog = Write("sql/CONTROL.cpy", SqlCatalog + "\n");
        var document = Export([catalog]);
        var other = Write("sql/OTHER.cpy", SqlCatalog + "\n");
        Objects(FirstStatement(document, "DELETE")["resourceBindings"])
            .Single(item => (string?)item["kind"] == "SQL_RELATION")["definitionSyntax"]!["range"]!["path"] = other;
        Save(ExportPath, document);

        Problems(Gate(sqlDeclarations: catalog)).Should().Equal("starforge-syntax-root-outside-inputs:SqlDeclareTable");
    }

    private const string RunProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-TRANSID PIC X(4) VALUE SPACES.
               01 WS-CNT PIC 9 VALUE 0.
               01 WS-TOKEN PIC X(16).
               PROCEDURE DIVISION.
                   PERFORM VARYING WS-CNT FROM 1 BY 1 UNTIL WS-CNT > 2
                       STRING 'OCR' DELIMITED BY SIZE
                              WS-CNT DELIMITED BY SIZE
                           INTO WS-TRANSID
                       END-STRING
                       EXEC CICS RUN TRANSID(WS-TRANSID) CHILD(WS-TOKEN)
                       END-EXEC
                   END-PERFORM.
                   EXEC CICS RETURN END-EXEC.
        """;

    private const string RunDefinitions = """
        DEFINE TRANSACTION(OCR1) GROUP(G) PROGRAM(AGY1) DYNAMIC(NO) ROUTABLE(NO) STATUS(ENABLED)
        DEFINE TRANSACTION(OCR2) GROUP(G) PROGRAM(AGY2) DYNAMIC(NO) ROUTABLE(NO) STATUS(ENABLED)
        DEFINE PROGRAM(AGY1) GROUP(G) LANGUAGE(COBOL) DYNAMIC(NO)
        DEFINE PROGRAM(AGY2) GROUP(G) LANGUAGE(COBOL) DYNAMIC(NO)
        """;

    private JsonObject ExportRun()
    {
        Write("estate/PROG.cbl", RunProgram + "\n");
        foreach (var name in new[] { "AGY1", "AGY2" })
            Write($"estate/{name}.cbl", $"       IDENTIFICATION DIVISION.\n       PROGRAM-ID. {name}.\n       PROCEDURE DIVISION.\n           GOBACK.\n");
        return Export(cicsDefinitions: [Write("csd/DEFS.csd", RunDefinitions + "\n")]);
    }

    private static List<JsonObject> Transactions(JsonObject document) =>
        Objects(FirstStatement(document, "RUN")["resourceBindings"]).Where(item => (string?)item["kind"] == "CICS_TRANSACTION").ToList();

    [Fact]
    public void RunTransidFromBoundedStringLoop_IsComplete()
    {
        var document = ExportRun();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Transactions(document).Select(item => (string?)item["name"]).Should().Equal("OCR1", "OCR2");
        var evidence = Gate();

        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!["EXEC_CICS"]!.GetValue<string>().Should().Be("complete");
    }

    [Fact]
    public void RunTransidProofClaimingAnotherTransaction_IsRejected()
    {
        var document = ExportRun();
        foreach (var transaction in Transactions(document))
            transaction["targetResolution"]!["transactionNames"] = new JsonArray("OCR1", "OCR3");
        Save(ExportPath, document);

        Problems(Gate()).Should().Equal("native-absence-proof-missing:EXEC_CICS");
    }

    [Fact]
    public void RunTransidLoopHeaderWithWiderBound_IsRejected()
    {
        var document = ExportRun();
        foreach (var transaction in Transactions(document))
        {
            var header = transaction["targetResolution"]!["loopHeaderSyntax"]!["children"]!.AsArray();
            header[^1] = new JsonObject { ["token"] = "3" };
        }
        Save(ExportPath, document);

        Problems(Gate()).Should().Equal("starforge-syntax-root-text-mismatch:PerformPhrase", "starforge-syntax-root-text-mismatch:PerformPhrase",
            "native-absence-proof-missing:EXEC_CICS");
    }

    private const string ReturnProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               PROCEDURE DIVISION.
                   EXEC CICS RETURN TRANSID('TRN1') END-EXEC.
        """;

    // IBM CSD defaults: an omitted DYNAMIC, ROUTABLE, STATUS or LANGUAGE needs no explicit value.
    [Theory]
    [InlineData("", "")]
    [InlineData(" ROUTABLE(YES)", "starforge-unsupported:cics:RETURN:transaction-attributes:TRN1")]
    [InlineData(" STATUS(DISABLED)", "starforge-unsupported:cics:RETURN:transaction-attributes:TRN1")]
    public void ReturnTransidOfTransactionWithCsdDefaults_IsCompleteUnlessAnAttributeIsExplicitlyOther(string extra, string refusal)
    {
        Write("estate/PROG.cbl", ReturnProgram + "\n");
        var csd = Write("csd/DEFS.csd", $"DEFINE TRANSACTION(TRN1) GROUP(G) PROGRAM(PROG){extra}\nDEFINE PROGRAM(PROG) GROUP(G)\n");

        var document = Export(cicsDefinitions: [csd]);

        if (refusal != "")
        {
            Strings(document["dependencyDiagnostics"]).Should().Equal(refusal);
            return;
        }

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var transaction = Objects(FirstStatement(document, "RETURN")["resourceBindings"]).Single();
        transaction["attributes"]!.ToJsonString().Should().Be(
            """{"program":"PROG","dynamic":"NO","routable":"NO","status":"ENABLED","dynamicProvenance":"cics-default","routableProvenance":"cics-default","statusProvenance":"cics-default"}""");
        Problems(Gate()).Should().BeEmpty();
    }

    private const string CsmtProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-MSG PIC X(10).
               PROCEDURE DIVISION.
                   EXEC CICS WRITEQ TD QUEUE('CSMT') FROM(WS-MSG) LENGTH(10)
                   END-EXEC.
                   EXEC CICS RETURN END-EXEC.
        """;

    private const string CsmtProfile = """
        {"schemaVersion": 1, "profileKind": "target-port", "profileName": "test-target", "runtimeContracts": {},
         "cicsSuppliedTdQueues": {"CSMT": {"kind": "cics-supplied-td-queue", "platform": "IBM CICS Transaction Server for z/OS",
           "documentation": ["https://www.ibm.com/docs/en/cics-ts/6.x?topic=resources-required-tdqueue-definitions"],
           "supplyingGroup": "DFHDCTG", "purpose": "Terminal error and abend messages", "targetSemantics": "Write to the message log."}}}
        """;

    [Fact]
    public void WriteqTdToCicsSuppliedQueue_BindsTheProfileEntryWithoutACsdDefinition()
    {
        Write("estate/PROG.cbl", CsmtProgram + "\n");
        var profile = Write("profile.json", CsmtProfile + "\n");

        Strings(Export()["dependencyDiagnostics"]).Should().Equal("starforge-unsupported:cics:WRITEQ:queue-definition:CSMT");
        var document = Export(profile: profile);

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var evidence = Gate(profile: profile);
        Problems(evidence).Should().BeEmpty();
        Objects(evidence["definitions"]).Select(item => ((string?)item["kind"], (string?)item["name"], (string?)item["path"]))
            .Should().Contain(("CICS_TDQUEUE", "CSMT", "profile.json"));

        Objects(FirstStatement(document, "WRITEQ")["resourceBindings"]).Single(item => (string?)item["kind"] == "CICS_TDQUEUE")
            ["definition"]!["supplyingGroup"] = "USERGRP";
        Save(ExportPath, document);
        Problems(Gate(profile: profile)).Should().Contain("native-absence-proof-missing:EXEC_CICS");
    }

    private const string TsQueueProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-QUEUE PIC X(8).
               01 WS-MSG PIC X(10).
               01 WS-LEN PIC S9(4) COMP.
               01 WS-RESP PIC S9(8) COMP.
               PROCEDURE DIVISION.
                   MOVE 'Q1' TO WS-QUEUE.
                   EXEC CICS WRITEQ TS QUEUE(WS-QUEUE) FROM(WS-MSG)
                        LENGTH(10) RESP(WS-RESP) NOSUSPEND
                   END-EXEC.
                   EXEC CICS READQ TS QUEUE(WS-QUEUE) INTO(WS-MSG)
                        LENGTH(WS-LEN) ITEM(1) RESP(WS-RESP)
                   END-EXEC.
                   IF WS-RESP = DFHRESP(QIDERR) CONTINUE END-IF.
                   EXEC CICS READQ QNAME('SCRATCH-QUEUE-01') INTO(WS-MSG)
                        NEXT
                   END-EXEC.
                   EXEC CICS DELETEQ TS QUEUE(WS-QUEUE) RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS RETURN END-EXEC.
        """;

    [Fact]
    public void TsQueueCommands_BindLiteralOrRuntimeQueueNamesWithoutADefinition()
    {
        Write("estate/PROG.cbl", TsQueueProgram + "\n");
        var document = Export();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var queues = Objects(document["dependencyDialectStatements"])
            .Where(statement => statement["resourceBindings"] is not null).SelectMany(statement => Objects(statement["resourceBindings"]))
            .Where(binding => (string?)binding["kind"] == "CICS_TSQUEUE").ToList();
        queues.Select(binding => ((string?)binding["name"], (string?)binding["targetResolution"]!["kind"])).Should().Equal(
            ("WS-QUEUE", "runtime-data-item"), ("WS-QUEUE", "runtime-data-item"), ("SCRATCH-QUEUE-01", "literal"),
            ("WS-QUEUE", "runtime-data-item"));
        var evidence = Gate();
        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!["EXEC_CICS"]!.GetValue<string>().Should().Be("complete");

        queues[0]["name"] = "OTHERQ";
        Save(ExportPath, document);
        Problems(Gate()).Should().Contain("native-absence-proof-missing:EXEC_CICS");
    }

    [Theory]
    [InlineData("WRITEQ QUEUE('Q1') FROM(WS-MSG) SYSID('S1')", "WRITEQ:ts-queue-options")]
    [InlineData("READQ TS QUEUE(WS-QUEUE) LENGTH(WS-LEN)", "READQ:ts-queue-options")]
    [InlineData("READQ TD QUEUE('CSMT') INTO(WS-MSG)", "READQ:queue")]
    [InlineData("DELETEQ TS QUEUE('QUEUE-NAME-TOO-LONG')", "DELETEQ:literal:QUEUE")]
    public void TsQueueCommandsWithUnsupportedOptions_AreStillRefused(string command, string reason)
    {
        Write("estate/PROG.cbl", TsQueueProgram.Replace("EXEC CICS RETURN END-EXEC.", "EXEC CICS " + command + "\n                   END-EXEC.", StringComparison.Ordinal) + "\n");

        Strings(Export()["dependencyDiagnostics"]).Should().Contain("starforge-unsupported:cics:" + reason);
    }

    private const string TerminalProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-RECV PIC X(80).
               01 WS-LEN PIC S9(4) COMP.
               01 WS-RESP PIC S9(8) COMP.
               PROCEDURE DIVISION.
               MAIN-PARA.
                   EXEC CICS HANDLE AID CLEAR(END-PARA) PF3(END-PARA)
                        PA1
                   END-EXEC.
                   EXEC CICS RECEIVE INTO(WS-RECV) LENGTH(WS-LEN)
                        RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS RECEIVE END-EXEC.
               END-PARA.
                   EXEC CICS RETURN END-EXEC.
        """;

    private void WriteWith(string program, string command) =>
        Write("estate/PROG.cbl", program.Replace("EXEC CICS RETURN END-EXEC.", "EXEC CICS " + command + "\n                   END-EXEC.\n"
            + "                   EXEC CICS RETURN END-EXEC.", StringComparison.Ordinal) + "\n");

    // The migration gate re-checks CICS evidence before any model call, so new commands must pass it too.
    private void MigrationGateAccepts()
    {
        RektEvidence.Write(Source, Relative, Output, 0, null, null, null, null, NativeProducer.Starforge);
        var file = new CobolToQuarkusMigration.Models.CobolFile { FileName = "PROG.cbl", FilePath = ProgramPath, Content = File.ReadAllText(ProgramPath) };
        new CobolToQuarkusMigration.Agents.Infrastructure.Facts.DependencyEvidenceGate(Output).RequireVerified([file], Source);
    }

    [Fact]
    public void ReceiveWithoutMapAndHandleAid_BindTheirDataAndLabels()
    {
        Write("estate/PROG.cbl", TerminalProgram + "\n");
        var document = Export();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Objects(FirstStatement(document, "HANDLE")["resourceBindings"]).Select(item => ((string?)item["kind"], (string?)item["name"]))
            .Should().Equal(("CICS_LABEL", "END-PARA"), ("CICS_LABEL", "END-PARA"));
        var evidence = Gate();
        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!["EXEC_CICS"]!.GetValue<string>().Should().Be("complete");
        MigrationGateAccepts();

        FirstStatement(document, "HANDLE")["syntax"]!["children"]!.AsArray().Add(new JsonObject
        {
            ["node"] = "CicsOption", ["children"] = new JsonArray(new JsonObject { ["token"] = "RESP" }),
        });
        Save(ExportPath, document);
        Problems(Gate()).Should().Contain("native-absence-proof-missing:EXEC_CICS");
    }

    [Theory]
    [InlineData("RECEIVE INTO(WS-RECV)", "RECEIVE:receive-options")]
    [InlineData("RECEIVE LENGTH(WS-LEN) NOTRUNCATE", "RECEIVE:receive-options")]
    [InlineData("HANDLE AID PF25(END-PARA)", "HANDLE:aid-options")]
    [InlineData("HANDLE AID CLEAR(END-PARA) CLEAR", "HANDLE:aid-options")]
    public void ReceiveAndHandleAidWithInvalidOptions_AreRefused(string command, string reason)
    {
        WriteWith(TerminalProgram, command);

        Strings(Export()["dependencyDiagnostics"]).Should().Contain("starforge-unsupported:cics:" + reason);
    }

    private const string CounterProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-COUNTER PIC X(16) VALUE 'APPCUSTNUM'.
               01 WS-POOL PIC X(8) VALUE 'APPPOOL'.
               01 WS-NAME.
                  03 WS-PREFIX PIC X(4) VALUE 'APP0'.
                  03 WS-SUFFIX PIC X(6).
               01 WS-VALUE PIC S9(8) COMP.
               01 WS-RESP PIC S9(8) COMP.
               01 WS-DATA PIC X(20).
               01 WS-CHAN PIC X(16) VALUE 'DFHEP.DATA.00001'.
               PROCEDURE DIVISION.
                   EXEC CICS DEFINE COUNTER(WS-COUNTER) POOL(WS-POOL)
                        VALUE(WS-VALUE) RESP(WS-RESP)
                   END-EXEC.
                   MOVE 'ICUS00' TO WS-SUFFIX.
                   EXEC CICS GET COUNTER(WS-NAME) POOL(WS-POOL)
                        VALUE(WS-VALUE) RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS QUERY DCOUNTER('APPTOTAL') VALUE(WS-VALUE)
                        NOSUSPEND
                   END-EXEC.
                   EXEC CICS DELETE COUNTER(WS-COUNTER) POOL(WS-POOL)
                        RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS GET CONTAINER(WS-CHAN) INTO(WS-DATA)
                        RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS PUT CONTAINER('REPLY') FROM(WS-DATA)
                   END-EXEC.
                   EXEC CICS RETURN END-EXEC.
        """;

    [Fact]
    public void NamedCountersAndCurrentChannelContainers_AreBoundWithoutADefinition()
    {
        Write("estate/PROG.cbl", CounterProgram + "\n");
        var document = Export();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var counters = Objects(document["dependencyDialectStatements"])
            .Where(statement => statement["resourceBindings"] is not null).SelectMany(statement => Objects(statement["resourceBindings"]))
            .Where(binding => (string?)binding["kind"] == "CICS_COUNTER").ToList();
        counters.Select(binding => ((string?)binding["name"], (string?)binding["counterType"], (string?)binding["targetResolution"]!["kind"],
                (string?)binding["pool"]!["name"]))
            .Should().Equal(("APPCUSTNUM", "COUNTER", "immutable-working-storage-literal", "APPPOOL"),
                ("WS-NAME", "COUNTER", "runtime-data-item", "APPPOOL"), ("APPTOTAL", "DCOUNTER", "literal", null),
                ("APPCUSTNUM", "COUNTER", "immutable-working-storage-literal", "APPPOOL"));
        FirstStatement(document, "DELETE")["bindingBasis"]!.GetValue<string>().Should().Be("parsed-cics-counter-operation");
        var evidence = Gate();
        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!["EXEC_CICS"]!.GetValue<string>().Should().Be("complete");
        MigrationGateAccepts();

        counters[0]["pool"]!["name"] = "OTHERPL";
        Save(ExportPath, document);
        Problems(Gate()).Should().Contain("native-absence-proof-missing:EXEC_CICS");
    }

    [Theory]
    [InlineData("GET COUNTER(WS-COUNTER) RESP(WS-RESP)", "GET:counter-options")]
    [InlineData("DEFINE COUNTER('C1') MINIMUM(1)", "DEFINE:counter-options")]
    [InlineData("UPDATE COUNTER('C1') DCOUNTER('C2') VALUE(WS-VALUE)", "UPDATE:counter-options")]
    [InlineData("REWIND COUNTER('C1') POOL('9POOL')", "REWIND:counter-name:POOL")]
    [InlineData("REWIND COUNTER('C1') POOL('POOLNAME9')", "REWIND:literal:POOL")]
    [InlineData("GET CONTAINER('C1') ACTIVITY('A1') INTO(WS-DATA)", "GET:container-options")]
    public void CounterAndContainerCommandsWithInvalidOptions_AreRefused(string command, string reason)
    {
        WriteWith(CounterProgram, command);

        Strings(Export()["dependencyDiagnostics"]).Should().Contain("starforge-unsupported:cics:" + reason);
    }

    private const string GenericReadProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-KEY PIC X(8).
               01 WS-REC PIC X(80).
               01 WS-KEYLEN PIC S9(4) COMP VALUE 4.
               PROCEDURE DIVISION.
                   EXEC CICS READ FILE('CUSTF') INTO(WS-REC)
                        RIDFLD(WS-KEY) KEYLENGTH(WS-KEYLEN) GENERIC GTEQ
                   END-EXEC.
                   EXEC CICS RETURN END-EXEC.
        """;

    [Theory]
    [InlineData("KEYLENGTH(WS-KEYLEN) GENERIC GTEQ", "")]
    [InlineData("GENERIC GTEQ", "starforge-unsupported:cics:READ:file-option")]
    public void ReadGeneric_IsBoundOnlyWithAKeyLength(string options, string refusal)
    {
        Write("estate/PROG.cbl", GenericReadProgram.Replace("KEYLENGTH(WS-KEYLEN) GENERIC GTEQ", options, StringComparison.Ordinal) + "\n");
        var csd = Write("csd/DEFS.csd", "DEFINE FILE(CUSTF) GROUP(G) DSNAME(A.CUST) RECORDSIZE(80) KEYLENGTH(8)\n");

        var document = Export(cicsDefinitions: [csd]);

        if (refusal != "")
        {
            Strings(document["dependencyDiagnostics"]).Should().Equal(refusal);
            return;
        }

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Problems(Gate()).Should().BeEmpty();
        MigrationGateAccepts();
    }

    private const string StartProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-RESP PIC S9(8) COMP.
               PROCEDURE DIVISION.
                   EXEC CICS START TRANSID('TRN1') AFTER MINUTES(1)
                        RESP(WS-RESP)
                   END-EXEC.
                   EXEC CICS RETURN END-EXEC.
        """;

    [Fact]
    public void StartTransid_BindsTheTransactionAndRunsItsProgram()
    {
        Write("estate/PROG.cbl", StartProgram + "\n");
        Write("estate/AGY1.cbl", "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. AGY1.\n       PROCEDURE DIVISION.\n           GOBACK.\n");
        var csd = Write("csd/DEFS.csd", "DEFINE TRANSACTION(TRN1) GROUP(G) PROGRAM(AGY1)\nDEFINE PROGRAM(AGY1) GROUP(G)\n");

        var document = Export(cicsDefinitions: [csd]);

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var transaction = Objects(FirstStatement(document, "START")["resourceBindings"]).Single(item => (string?)item["kind"] == "CICS_TRANSACTION");
        ((string?)transaction["controlEffect"]).Should().Be("interval-start");
        Objects(document["dependencies"]).Select(item => (string?)item["dependencyKind"]).Should().Contain("CICS_RUN");
        var evidence = Gate();
        Problems(evidence).Should().BeEmpty();
        evidence["coverage"]!["EXEC_CICS"]!.GetValue<string>().Should().Be("complete");
        MigrationGateAccepts();

        transaction["controlEffect"] = "transaction-continuation";
        Save(ExportPath, document);
        Problems(Gate()).Should().Contain("native-absence-proof-missing:EXEC_CICS");
    }

    [Theory]
    [InlineData("START TRANSID('TRN1') FROM(WS-RESP)", "START:start-options")]
    [InlineData("START TRANSID('TRN1') INTERVAL(10) AFTER SECONDS(5)", "START:start-options")]
    [InlineData("START TRANSID('TRN1') AFTER", "START:start-options")]
    [InlineData("START TRANSID('TRN9')", "START:transaction-definition:TRN9")]
    public void StartWithUnsupportedOptionsOrAnUndefinedTransaction_IsRefused(string command, string reason)
    {
        WriteWith(StartProgram, command);
        var csd = Write("csd/DEFS.csd", "DEFINE TRANSACTION(TRN1) GROUP(G) PROGRAM(AGY1)\nDEFINE PROGRAM(AGY1) GROUP(G)\n");

        Strings(Export(cicsDefinitions: [csd])["dependencyDiagnostics"]).Should().Contain("starforge-unsupported:cics:" + reason);
    }

    private const string ReplacingProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               COPY NAMES REPLACING ==:P:== BY ==WS==.
               PROCEDURE DIVISION.
                   EXEC CICS XCTL PROGRAM(WS-NEXT) END-EXEC.
        """;

    private JsonObject ExportReplacing()
    {
        Write("estate/PROG.cbl", ReplacingProgram + "\n");
        Write("estate/NAMES.cpy", "       01 :P:-NEXT PIC X(8) VALUE 'SUBPROG'.\n");
        return Export(cicsDefinitions: [Write("csd/DEFS.csd", "DEFINE PROGRAM(SUBPROG) GROUP(G) LANGUAGE(COBOL) DYNAMIC(NO)\n")]);
    }

    private static JsonObject ReplacingPiece(JsonObject document) =>
        Objects(FirstStatement(document, "XCTL")["resourceBindings"]).Single(item => (string?)item["kind"] == "CICS_PROGRAM")
            ["targetResolution"]!["definitionSyntax"]!["replacing"]!["statement"]![0]!.AsObject();

    [Fact]
    public void XctlTargetFromReplacedCopybookEntry_IsComplete()
    {
        var document = ExportReplacing();

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        Problems(Gate()).Should().BeEmpty();
    }

    [Fact]
    public void ReplacingProofWithTamperedStatementHash_IsRejected()
    {
        var document = ExportReplacing();
        ReplacingPiece(document)["textSha256"] = new string('0', 64);
        Save(ExportPath, document);

        Problems(Gate()).Should().Equal("starforge-syntax-root-replacing-invalid:DataEntry");
    }

    [Fact]
    public void ReplacingProofNamingAnotherCopybook_IsRejected()
    {
        var document = ExportReplacing();
        var piece = ReplacingPiece(document);
        piece["path"] = Write("estate/OTHER.cbl", File.ReadAllText(ProgramPath));
        Save(ExportPath, document);

        Problems(Gate()).Should().Equal("starforge-syntax-root-replacing-invalid:DataEntry");
    }

    private const string DynamicCallProgram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               01 WS-PGM PIC X(8) VALUE 'DSNTIAC'.
               01 WS-A PIC X(4).
               PROCEDURE DIVISION.
                   CALL WS-PGM USING WS-A WS-A WS-A WS-A WS-A.
                   GOBACK.
        """;

    // DSNTIAC is one of the documented services the gate knows; the leaf must carry its exact documented contract.
    private const string DsntiacProfile = """
        {"schemaVersion": 1, "profileKind": "target-port", "profileName": "test-target", "runtimeContracts": {"DSNTIAC": {
          "kind": "documented-platform-service", "platform": "IBM Db2 for z/OS",
          "documentation": ["https://www.ibm.com/docs/en/db2-for-zos/13.0.0?topic=statements-handling-sql-error-codes-in-cobol-applications"],
          "parameters": [
            {"name": "eib", "passing": "BY REFERENCE", "direction": "in", "representation": "test"},
            {"name": "commarea", "passing": "BY REFERENCE", "direction": "in", "representation": "test"},
            {"name": "sqlca", "passing": "BY REFERENCE", "direction": "in", "representation": "test"},
            {"name": "message", "passing": "BY REFERENCE", "direction": "out", "representation": "test"},
            {"name": "lrecl", "passing": "BY REFERENCE", "direction": "in", "representation": "test"}],
          "semantics": {"effect": "formats the SQLCA message"}}}}
        """;

    [Fact]
    public void DynamicCallOfImmutableRuntimeContractConstant_IsComplete()
    {
        var profile = Write("profile.json", DsntiacProfile + "\n");
        Write("estate/PROG.cbl", DynamicCallProgram + "\n");
        var document = Export(profile: profile);

        Strings(document["dependencyDiagnostics"]).Should().BeEmpty();
        var evidence = Gate(profile: profile);

        Problems(evidence).Should().BeEmpty();
        Objects(evidence["definitions"]).Select(item => ((string?)item["kind"], (string?)item["name"]))
            .Should().Contain(("RUNTIME_CONTRACT", "DSNTIAC"));
    }

    [Fact]
    public void DynamicCallResolutionNamingAnotherOperand_IsRejected()
    {
        var profile = Write("profile.json", DsntiacProfile + "\n");
        Write("estate/PROG.cbl", DynamicCallProgram + "\n");
        var document = Export(profile: profile);
        Objects(document["dependencies"]).Single()["runtimeContract"]!["targetResolution"]!["operand"] = "WS-A";
        Save(ExportPath, document);

        Problems(Gate(profile: profile)).Should().Equal("dynamic-CALL-target-unresolved",
            "native-runtime-contract-unverified:DSNTIAC:invalid documented runtime-contract leaf");
    }
}

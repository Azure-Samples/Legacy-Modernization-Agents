using System.Text;
using Starforge.Cobol.Coverage;
using Starforge.Cobol.Dialect;
using Starforge.Cobol.Emit;
using Starforge.Cobol.Native;
using Starforge.Cobol.Syntax;
using static Starforge.Cobol.Tests.Fixed;

namespace Starforge.Cobol.Tests;

// Taught site rules (Config/starforge-dialect.local.json): they add readings only where Starforge had none.
public sealed class DialectRulesTests : IDisposable
{
    private readonly TestEstate _estate = new();

    public void Dispose() => _estate.Dispose();

    private CompilationResult Process(DialectRules? rules, params string[] lines)
    {
        _estate.Write("src/MAIN.cbl", lines);
        return new CobolFrontEnd(new FrontEndOptions(new[] { _estate.Root }, Rules: rules)).Process(Path.Combine(_estate.Root, "src/MAIN.cbl"));
    }

    private static string[] Procedure(params string[] statements) =>
    [
        A("IDENTIFICATION DIVISION."),
        A("PROGRAM-ID. MAIN."),
        A("DATA DIVISION."),
        A("WORKING-STORAGE SECTION."),
        A("01  WS-A PIC X(4)."),
        A("PROCEDURE DIVISION."),
        .. statements,
        B("GOBACK."),
    ];

    private static DialectRules Statement(string end, StatementEffects effects = StatementEffects.Unknown)
        => DialectRules.Create([new DialectRule("site-trace", DialectRuleKind.Statement, "XTRACE", end, effects)]);

    private static string? ParseDiagnostics(CompilationResult r)
        => RektEmitter.Render(r, "est/src/MAIN.cbl")
            .Where(f => f.RelativePath.EndsWith("parse-diagnostics.json", StringComparison.Ordinal))
            .Select(f => Encoding.UTF8.GetString(f.ToBytes()))
            .SingleOrDefault();

    [Fact]
    public void CopyAliasIncludesTheMemberLikeCopy()
    {
        _estate.Write("copy/PANREC.cpy", A("01  PAN-REC."), B("05  PR-ID PIC 9(4)."));
        string[] program = [A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. MAIN."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
            A("+INCLUDE PANREC"), A("PROCEDURE DIVISION."), B("MOVE 1 TO PR-ID."), B("GOBACK.")];

        Process(null, program).UnreadableSource().Should().ContainSingle();

        var taught = Process(DialectRules.Create([new DialectRule("site-include", DialectRuleKind.CopyAlias, "+include")]), program);
        taught.UnreadableSource().Should().BeEmpty();
        taught.Programs[0].Items.Select(i => i.Name).Should().Contain("PR-ID");
        taught.TaughtUses.Should().ContainSingle().Which.Should().Match<TaughtUse>(u => u.RuleId == "site-include" && u.Range.StartLine == 5);
        ParseDiagnostics(taught).Should().BeNull();
    }

    [Fact]
    public void StatementRuleReadsToItsEndWordAndNeverCountsAsParsed()
    {
        var lines = Procedure(B("XTRACE WS-A 'X' END-XTRACE"), B("MOVE 'B' TO WS-A."));
        Process(null, lines).UnreadableSource().Should().NotBeEmpty();

        var r = Process(Statement("END-XTRACE"), lines);

        r.UnreadableSource().Should().BeEmpty();
        var statements = r.Syntax.Programs[0].Procedure!.AllStatements().ToList();
        statements.OfType<TaughtStatement>().Should().ContainSingle().Which.EffectsKnown.Should().BeFalse();
        statements.OfType<MoveStatement>().Should().ContainSingle();
        r.Coverage.ByReason.Should().ContainKey("Unsupported(taught-statement)");
        r.Coverage.Count(CoverageClass.Unaccounted).Should().Be(0);
        ParseDiagnostics(r).Should().Contain("\"taught statement\"").And.Contain("XTRACE (rule site-trace, effects unknown) at MAIN.cbl line 7");
    }

    [Fact]
    public void ConfirmedNoEffectStatementDoesNotMakeEvidencePartial()
        => ParseDiagnostics(Process(Statement("period", StatementEffects.None), Procedure(B("XTRACE WS-A.")))).Should().BeNull();

    [Fact]
    public void PeriodRuleDoesNotSwallowAFollowingStatement()
    {
        var r = Process(Statement("period"), Procedure(B("XTRACE WS-A MOVE 'B' TO WS-A.")));

        r.UnreadableSource().Select(d => d.Code).Should().Equal("taught-statement-boundary");
        r.Syntax.Programs[0].Procedure!.AllStatements().OfType<MoveStatement>().Should().ContainSingle();
        r.TaughtUses.Should().BeEmpty();
    }

    [Fact]
    public void ATaughtStatementIsNotReadAsAReceivingItem()
    {
        var lines = Procedure(B("MOVE 'B' TO WS-A"), B("XTRACE 'X' WS-A."));
        Process(null, lines).UnreadableSource().Should().NotBeEmpty();

        var r = Process(Statement("period"), lines);

        r.UnreadableSource().Should().BeEmpty();
        var statements = r.Syntax.Programs[0].Procedure!.AllStatements().ToList();
        statements.OfType<MoveStatement>().Should().ContainSingle().Which.Targets.Should().ContainSingle();
        statements.OfType<TaughtStatement>().Should().ContainSingle();
    }

    [Theory]
    [InlineData("""{"version":1,"rules":[{"id":"m","kind":"statement","word":"MOVE","end":"period"}]}""", "MOVE is a word Starforge already reads")]
    [InlineData("""{"version":1,"rules":[{"id":"n","kind":"notProgram","paths":["est/*.cbl"]}]}""", "must be an exact path")]
    [InlineData("""{"version":1,"rules":[{"id":"c","kind":"copyAlias","word":"COPY"}]}""", "COPY is a word Starforge already reads")]
    [InlineData("""{"version":1,"rules":[{"id":"i","kind":"copyAlias","word":"-INC"}]}""", "-INC is a word Starforge already reads")]
    [InlineData("""{"version":1,"rules":[{"id":"p","kind":"copyAlias","word":"++INCLUDE"}]}""", "++INCLUDE is a word Starforge already reads")]
    [InlineData("""{"version":1,"rules":[{"id":"e","kind":"exec","word":"CICS"}]}""", "EXEC CICS is an interface Starforge already reads")]
    [InlineData("""{"version":2,"rules":[]}""", "\"version\" must be 1")]
    public void InvalidRulesAreRejected(string json, string message)
        => FluentActions.Invoking(() => DialectRules.Parse(json)).Should().Throw<InvalidDataException>().WithMessage($"*{message}*");

    [Fact]
    public void NextStatementAndCommentRulesHandleLegacyOsVsVerbsAndTraceDirectives()
    {
        var lines = new[]
        {
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            A("01  WS-A PIC X(8)."),
            A("PROCEDURE DIVISION."),
            A("0000-MAIN."),
            B("NOTE THIS NOTE FIELD MENTIONS ENTRY AND MOVE."),
            B("     BOTH SENTENCES ARE COMMENTARY BEFORE CODE."),
            B("IF WS-A = SPACES"),
            B("    READY TRACE"),
            B("    EXAMINE WS-A TALLYING ALL ';'"),
            B("    IF TALLY > 0"),
            B("        EXAMINE WS-A REPLACING ALL ';' BY ','"),
            B("    END-IF"),
            B("    EXHIBIT NAMED WS-A"),
            B("END-IF"),
            B("TRANSFORM WS-A FROM 'abc' TO 'ABC'"),
            B("MOVE 'DONE' TO WS-A"),
            B("RESET TRACE."),
            B("GOBACK."),
        };

        Process(null, lines).UnreadableSource().Should().NotBeEmpty();

        var rules = DialectRules.Create([
            new DialectRule("stmt-note", DialectRuleKind.Statement, "NOTE", DialectRule.CommentEnd),
            new DialectRule("stmt-examine", DialectRuleKind.Statement, "EXAMINE", DialectRule.NextStatementEnd),
            new DialectRule("stmt-exhibit", DialectRuleKind.Statement, "EXHIBIT", DialectRule.NextStatementEnd),
            new DialectRule("stmt-transform", DialectRuleKind.Statement, "TRANSFORM", DialectRule.NextStatementEnd),
        ]);

        var result = Process(rules, lines);
        result.UnreadableSource().Should().BeEmpty();
        var taught = result.Syntax.Programs[0].Procedure!.AllStatements().OfType<TaughtStatement>().ToList();
        taught.Select(t => (t.Verb, t.EffectsKnown)).Should().Equal(
            ("NOTE", true),
            ("EXAMINE", false),
            ("EXAMINE", false),
            ("EXHIBIT", false),
            ("TRANSFORM", false));
        var diagnostics = ParseDiagnostics(result)!;
        diagnostics.Should().Contain("EXAMINE (rule stmt-examine, effects unknown)")
            .And.Contain("EXHIBIT (rule stmt-exhibit, effects unknown)")
            .And.Contain("TRANSFORM (rule stmt-transform, effects unknown)")
            .And.NotContain("NOTE (rule stmt-note");
        var native = NativeExporter.Export(new NativeExportOptions(Path.Combine(_estate.Root, "src/MAIN.cbl"), _estate.Root, Rules: rules)).ToJsonString();
        native.Should().Contain("starforge-unsupported:taught-statement:EXAMINE")
            .And.Contain("starforge-unsupported:taught-statement:EXHIBIT")
            .And.Contain("starforge-unsupported:taught-statement:TRANSFORM")
            .And.NotContain("taught-statement:NOTE");
    }

    [Fact]
    public void BadNextStatementRuleBreakingNeighbouringStatementsIsRejectedByVerify()
    {
        _estate.Write("src/A.cbl",
            A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. A."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
            A("01  BADWORD PIC X(4)."), A("PROCEDURE DIVISION."),
            B("BADWORD 'X'"), B("GOBACK."));
        _estate.Write("src/B.cbl",
            A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. B."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
            A("01  BADWORD PIC X(4)."), A("PROCEDURE DIVISION."),
            B("MOVE 'OK' TO BADWORD."), B("GOBACK."));

        var scan = TeachScan.Run(new[] { _estate.Root }, DialectRules.Empty);
        var group = scan.Groups.Should().ContainSingle(g => g.Word == "BADWORD").Subject;
        var badCandidate = DialectRules.Create([new DialectRule("stmt-badword", DialectRuleKind.Statement, "BADWORD", DialectRule.NextStatementEnd)]);

        var check = scan.Verify(group, badCandidate);
        check.Passed.Should().BeFalse();
        check.NewSites.Should().ContainSingle(s => s.Program.EndsWith("B.cbl", StringComparison.Ordinal));
    }

    [Fact]
    public void ColumnOneLibrarianIncAndPanvaletIncludeWorkWithoutBreakingContinuationsOrSequenceNumbers()
    {
        _estate.Write("copy/INCREC.cpy", A("01  INC-REC."), B("05  INC-A PIC X(12)."));
        _estate.Write("copy/COL8REC.cpy", A("01  COL8-REC."), B("05  COL8-B PIC X(4)."));
        _estate.Write("copy/PAN1REC.cpy", A("01  PAN1-REC."), B("05  PAN1-C PIC X(4)."));
        _estate.Write("copy/PAN8REC.cpy", A("01  PAN8-REC."), B("05  PAN8-D PIC X(4)."));
        var lines = new[]
        {
            "000100 IDENTIFICATION DIVISION.",
            "000200 PROGRAM-ID. MAIN.",
            "000300* -INC NOT-AN-INCLUDE",
            "000350* ++INCLUDE NOT-AN-INCLUDE",
            "000400 DATA DIVISION.",
            "000500 WORKING-STORAGE SECTION.",
            "-INC INCREC",
            A("-INC COL8REC"),
            "++INCLUDE PAN1REC",
            A("++INCLUDE PAN8REC."),
            "000600 01  WS-CONT PIC X(12) VALUE 'HELLO-",
            "000700-    'WORLD'.",
            "000800 PROCEDURE DIVISION.",
            "000900     MOVE WS-CONT TO INC-A.",
            "001000     MOVE 'X' TO COL8-B PAN1-C PAN8-D.",
            "001100     GOBACK.",
        };

        var parsed = Process(null, lines);
        parsed.UnreadableSource().Should().BeEmpty();
        parsed.TaughtUses.Should().BeEmpty();
        parsed.Programs[0].Items.Select(i => i.Name).Should().Contain(["INC-A", "COL8-B", "PAN1-C", "PAN8-D", "WS-CONT"]);
        ParseDiagnostics(parsed).Should().BeNull();
    }

    [Fact]
    public void CustomExecBlockIsUnreadableUntilTaughtAndExportsHonestUnknownEffects()
    {
        var lines = Procedure(
            B("EXEC SITELOG"),
            B("    EVENT('UPD') KEY(WS-A)"),
            B("END-EXEC"),
            B("MOVE 'OK' TO WS-A."));

        var untaught = Process(null, lines);
        var err = untaught.UnreadableSource().Should().ContainSingle().Subject;
        err.Code.Should().Be("exec-unknown-kind");
        err.Range!.Value.StartLine.Should().Be(7);
        err.Range!.Value.StartColumn.Should().Be(17);

        var rules = DialectRules.Create([new DialectRule("exec-sitelog", DialectRuleKind.Exec, "SITELOG")]);
        var taught = Process(rules, lines);
        taught.UnreadableSource().Should().BeEmpty();
        taught.TaughtUses.Should().ContainSingle()
            .Which.Should().Match<TaughtUse>(u => u.RuleId == "exec-sitelog" && u.Kind == DialectRuleKind.Exec && u.Word == "SITELOG");
        ParseDiagnostics(taught).Should().Contain("\"taught exec\"")
            .And.Contain("EXEC SITELOG (rule exec-sitelog, effects unknown) at MAIN.cbl line 7");
        var native = NativeExporter.Export(new NativeExportOptions(Path.Combine(_estate.Root, "src/MAIN.cbl"), _estate.Root, Rules: rules)).ToJsonString();
        native.Should().Contain("starforge-unsupported:taught-exec:SITELOG");

        var noEffects = DialectRules.Create([new DialectRule("exec-sitelog", DialectRuleKind.Exec, "SITELOG", Effects: StatementEffects.None)]);
        ParseDiagnostics(Process(noEffects, lines)).Should().BeNull();
    }

    [Fact]
    public void RulesRoundTripWithAStableHash()
    {
        var rules = DialectRules.Parse("""
            {"version":1,"rules":[
              {"id":"tx","kind":"notProgram","paths":["est/tx/B.cbl","est/tx/A.cbl"],"reason":"transaction members"},
              {"id":"site-trace","kind":"statement","word":"xtrace","end":"Period","effects":"none"}]}
            """);

        var again = DialectRules.Parse(rules.ToJson());
        again.ToJson().Should().Be(rules.ToJson());
        again.Sha256.Should().Be(rules.Sha256).And.HaveLength(64);
        again.NotProgram("est\\tx\\A.cbl")!.Id.Should().Be("tx");
        again.Statement("XTRACE")!.End.Should().Be(DialectRule.PeriodEnd);
        again.Without("tx").Rules.Should().ContainSingle();
    }

    [Fact]
    public void LooseRootProgramBesideEstateSubfolderIsScannedOnceAndIsolated()
    {
        _estate.Write("LOOSE.cbl",
            A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. LOOSE."),
            A("DATA DIVISION."), A("WORKING-STORAGE SECTION."), A("COPY SUBCPY."),
            A("PROCEDURE DIVISION."), B("GOBACK."));
        _estate.Write("sub/SUBCPY.cpy", A("01  SUB-REC PIC X(4)."));
        _estate.Write("sub/PROG.cbl",
            A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. PROG."),
            A("DATA DIVISION."), A("WORKING-STORAGE SECTION."), A("COPY SUBCPY."),
            A("PROCEDURE DIVISION."), B("XTRACE 'A'."), B("GOBACK."));

        var scan = TeachScan.Run([_estate.Root, Path.Combine(_estate.Root, "sub")], DialectRules.Empty);

        scan.Programs.Should().HaveCount(2);
        var loose = scan.Programs.Single(p => p.Program.EndsWith("/LOOSE.cbl", StringComparison.Ordinal));
        loose.MissingCopybooks.Should().Equal("SUBCPY");
        var nested = scan.Programs.Single(p => p.Program == "sub/PROG.cbl");
        nested.MissingCopybooks.Should().BeEmpty();
        var site = nested.Sites.Should().ContainSingle().Subject;
        site.Word.Should().Be("XTRACE");
        scan.Excerpt(site).Should().Contain("XTRACE");
    }

    [Fact]
    public void MergeLayersLocalRulesOverSharedRulesAndCliLoadsRepeatableRulesFlags()
    {
        var shared = DialectRules.Create(
        [
            new DialectRule("stmt-xtrace", DialectRuleKind.Statement, "XTRACE", DialectRule.PeriodEnd, StatementEffects.Unknown),
            new DialectRule("copy-shared", DialectRuleKind.CopyAlias, "+INC"),
            new DialectRule("excl-shared", DialectRuleKind.NotProgram, Paths: ["est/A.cbl", "est/B.cbl"]),
        ]);
        var local = DialectRules.Create(
        [
            new DialectRule("local-xtrace", DialectRuleKind.Statement, "XTRACE", DialectRule.NextStatementEnd, StatementEffects.None),
            new DialectRule("excl-local", DialectRuleKind.NotProgram, Paths: ["est/B.cbl"]),
        ]);

        var merged = DialectRules.Merge(shared, local);

        merged.Statement("XTRACE")!.Should().Match<DialectRule>(r =>
            r.Id == "local-xtrace" && r.End == DialectRule.NextStatementEnd && r.Effects == StatementEffects.None);
        merged.CopyAlias("+INC")!.Id.Should().Be("copy-shared");
        merged.NotProgram("est/A.cbl")!.Id.Should().Be("excl-shared");
        merged.NotProgram("est/B.cbl")!.Id.Should().Be("excl-local");

        var sharedFile = Path.Combine(_estate.Root, "shared-rules.json");
        var localFile = Path.Combine(_estate.Root, "local-rules.json");
        File.WriteAllText(sharedFile, shared.ToJson());
        File.WriteAllText(localFile, local.ToJson());

        var cliLoaded = Starforge.Cobol.Cli.CliApp.LoadRules(
            Starforge.Cobol.Cli.CommandLine.Parse(["--rules", sharedFile, "--rules", localFile]));
        cliLoaded.Sha256.Should().Be(merged.Sha256);
    }
}

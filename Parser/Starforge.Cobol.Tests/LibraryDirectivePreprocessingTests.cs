using System.Text.Json;
using Starforge.Cobol.Dialect;
using Starforge.Cobol.Emit;
using Starforge.Cobol.Preprocessing;
using static Starforge.Cobol.Tests.Fixed;

namespace Starforge.Cobol.Tests;

// Pre-COBOL library directive stage and four-class failure taxonomy (Preprocessor, Resolution, Parser, Semantic).
public sealed class LibraryDirectivePreprocessingTests : IDisposable
{
    private readonly TestEstate _estate = new();

    public void Dispose() => _estate.Dispose();

    private CompilationResult Process(string relativePath = "src/MAIN.cbl", DialectRules? rules = null) =>
        new CobolFrontEnd(new FrontEndOptions([_estate.Root], Rules: rules))
            .Process(Path.Combine(_estate.Root, relativePath));

    [Fact]
    public void NestedCopyPanvaletAndLibrarianIncludesExpandWithProvenanceAndPreserveCallerLineNumbers()
    {
        _estate.Write("copy/OUTER.cpy",
            A("01  OUTER-REC."),
            "++INCLUDE INNERPAN",
            B("05  OUTER-TAIL PIC X(2)."));
        _estate.Write("copy/INNERPAN.cpy",
            B("05  PAN-FIELD PIC 9(4)."),
            "-INC INNERLIB");
        _estate.Write("copy/INNERLIB.cpy",
            B("05  LIB-FIELD PIC X(6)."));
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            B("COPY OUTER."),
            "*++ PANVALET COMMENT LINE",
            A("01  AFTER-INCLUDE PIC X(3)."),
            A("PROCEDURE DIVISION."),
            B("MOVE 12 TO PAN-FIELD."),
            B("MOVE 'ABCDEF' TO LIB-FIELD."),
            B("MOVE 'XY' TO OUTER-TAIL."),
            B("MOVE 'END' TO AFTER-INCLUDE."),
            B("GOBACK."));

        var result = Process();

        result.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error).Should().BeEmpty();
        result.PreprocessorFailures().Should().BeEmpty();
        result.ResolutionFailures().Should().BeEmpty();
        result.ParserFailures().Should().BeEmpty();

        var items = result.Programs[0].Items;
        items.Select(i => i.Name).Should().Contain(["OUTER-REC", "PAN-FIELD", "LIB-FIELD", "OUTER-TAIL", "AFTER-INCLUDE"]);
        items.Single(i => i.Name == "AFTER-INCLUDE").Range.StartLine.Should().Be(7);

        result.Inclusions.Select(inc => (Path.GetFileName(inc.ResolvedPath!), inc.Directive, inc.Family))
            .Should().Equal(
                ("OUTER.cpy", "COPY", LibraryFamily.Cobol),
                ("INNERPAN.cpy", "++INCLUDE", LibraryFamily.Panvalet),
                ("INNERLIB.cpy", "-INC", LibraryFamily.Librarian));

        var recorded = result.Units
            .SelectMany(u => u.Source.LibraryDirectives.Select(d => (Path.GetFileName(u.Path), d.Line, d.Family, d.Kind, d.Support, d.MemberName)))
            .ToList();
        recorded.Should().Contain([
            ("MAIN.cbl", 6, LibraryFamily.Panvalet, LibraryDirectiveKind.Comment, LibraryDirectiveSupport.Supported, (string?)null),
            ("OUTER.cpy", 2, LibraryFamily.Panvalet, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported, "INNERPAN"),
            ("INNERPAN.cpy", 2, LibraryFamily.Librarian, LibraryDirectiveKind.Include, LibraryDirectiveSupport.Supported, "INNERLIB"),
        ]);

        using var buffer = new MemoryStream();
        using (var writer = new Utf8JsonWriter(buffer, JsonReport.WriterOptions))
        {
            JsonReport.WriteCoverage(writer, result, new PathDisplay([(_estate.Root, "estate")]));
        }

        using var json = JsonDocument.Parse(buffer.ToArray());
        json.RootElement.GetProperty("inclusions").EnumerateArray()
            .Select(i => i.TryGetProperty("directive", out var dir) ? dir.GetString() : "COPY")
            .Should().Equal("COPY", "++INCLUDE", "-INC");
    }

    [Fact]
    public void ColumnOneDirectivesSurviveSequenceStrippingWithoutBreakingContinuationLines()
    {
        _estate.Write("copy/PAN1.cpy", A("01  PAN-ONE PIC X(12)."));
        _estate.Write("copy/LIB1.cpy", A("01  LIB-ONE PIC X(4)."));
        _estate.Write("src/MAIN.cbl",
            "000100 IDENTIFICATION DIVISION.",
            "000200 PROGRAM-ID. MAIN.",
            "000300 DATA DIVISION.",
            "000400 WORKING-STORAGE SECTION.",
            "++INCLUDE PAN1",
            "-INC LIB1",
            "000700 PROCEDURE DIVISION.",
            "000800     MOVE 'HELLO ",
            "000900-         'WORLD!' TO PAN-ONE.",
            "001000     MOVE 'DONE' TO LIB-ONE.",
            "001100     GOBACK.");

        var result = Process();

        result.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error).Should().BeEmpty();
        result.Programs[0].Items.Select(i => i.Name).Should().Contain(["PAN-ONE", "LIB-ONE"]);
        result.Program.Source.LibraryDirectives.Select(d => (d.Family, d.MemberName))
            .Should().Equal((LibraryFamily.Panvalet, "PAN1"), (LibraryFamily.Librarian, "LIB1"));
    }

    [Theory]
    [InlineData("++INCLUDE MISSINGMEM", "MISSINGMEM")]
    [InlineData("-INC MISSINGMEM", "MISSINGMEM")]
    [InlineData("       COPY MISSINGMEM.", "MISSINGMEM")]
    public void MissingIncludeMemberIsClassifiedAsResolutionFailureNotParserFailure(string includeLine, string member)
    {
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            includeLine,
            A("PROCEDURE DIVISION."),
            B("GOBACK."));

        var result = Process();

        result.ResolutionFailures().Should().ContainSingle(d => d.Code == "missing-copybook" && d.Message.Contains(member));
        result.PreprocessorFailures().Should().BeEmpty();
        result.ParserFailures().Should().BeEmpty();
    }

    [Fact]
    public void CircularCrossFamilyIncludesFailDeterministicallyAsResolutionFailures()
    {
        _estate.Write("copy/LOOPA.cpy", "-INC LOOPB");
        _estate.Write("copy/LOOPB.cpy", "++INCLUDE LOOPA");
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            "++INCLUDE LOOPA",
            A("PROCEDURE DIVISION."),
            B("GOBACK."));

        var result = Process();

        result.ResolutionFailures().Should().ContainSingle(d => d.Code == "copy-cycle" && d.Category == FailureCategory.Resolution);
        result.PreprocessorFailures().Should().BeEmpty();
        result.ParserFailures().Should().BeEmpty();
    }

    [Theory]
    [InlineData("++CONTROL 0", "++CONTROL", "unsupported-library-directive")]
    [InlineData("++WRITE WORK,MOD1", "++WRITE", "unsupported-library-directive")]
    [InlineData("++INCLUDE MEMA,MEMB", "++INCLUDE", "unsupported-library-directive")]
    [InlineData("++INCLUDE", "++INCLUDE", "malformed-include-directive")]
    [InlineData("-OPT LIST", "-OPT", "unsupported-library-directive")]
    [InlineData("-SEL PROD", "-SEL", "unsupported-library-directive")]
    [InlineData("-END", "-END", "unsupported-library-directive")]
    public void RecognizedUnsupportedLibraryDirectivesReportPreprocessorFailureAtExactLine(string directive, string keyword, string expectedCode)
    {
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            directive,
            A("PROCEDURE DIVISION."),
            B("GOBACK."));

        var result = Process();

        result.ResolutionFailures().Should().BeEmpty();
        result.ParserFailures().Should().BeEmpty();
        var diag = result.PreprocessorFailures().Should().ContainSingle().Which;
        diag.Code.Should().Be(expectedCode);
        diag.Category.Should().Be(FailureCategory.Preprocessor);
        diag.Range!.Value.StartLine.Should().Be(3);
        diag.Message.Should().Contain(keyword);
    }

    [Theory]
    [InlineData("++CUSTOM PARM1", "++CUSTOM")]
    [InlineData("+INCLUDE SITEBOOK", "+INCLUDE")]
    [InlineData("       %ACTIVATE MYMACRO", "%ACTIVATE")]
    public void UnknownSuspectedLibraryDirectivesReportPreprocessorFailureUntilExplicitlySupported(string directive, string keyword)
    {
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            directive,
            A("PROCEDURE DIVISION."),
            B("GOBACK."));

        var result = Process();

        result.ParserFailures().Should().BeEmpty();
        var diag = result.PreprocessorFailures().Should().ContainSingle().Which;
        diag.Code.Should().Be("unknown-library-directive");
        diag.Category.Should().Be(FailureCategory.Preprocessor);
        diag.Range!.Value.StartLine.Should().Be(4);
        diag.Message.Should().Contain(keyword);
    }

    [Fact]
    public void TaughtCopyIncludeDirectivesWorkInColumnOneAreaAAndNestedCopybooks()
    {
        _estate.Write("copy/OUTER.cpy",
            A("01  OUTER-GRP."),
            "%INCLUDE INNER");
        _estate.Write("copy/INNER.cpy",
            B("05  TAUGHT-FLD PIC X(5)."));
        _estate.Write("src/MAIN.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MAIN."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            "+INCLUDE OUTER",
            A("PROCEDURE DIVISION."),
            B("MOVE 'READY' TO TAUGHT-FLD."),
            B("GOBACK."));

        var untaught = Process();
        untaught.PreprocessorFailures().Should().NotBeEmpty();
        untaught.ParserFailures().Should().BeEmpty();

        var shared = DialectRules.Create([new DialectRule("shared-plus-inc", DialectRuleKind.CopyAlias, "+INCLUDE")]);
        var local = DialectRules.Create([new DialectRule("local-pct-inc", DialectRuleKind.CopyAlias, "%INCLUDE")]);
        var merged = DialectRules.Merge(shared, local);

        var taught = Process(rules: merged);
        taught.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error).Should().BeEmpty();
        taught.Programs[0].Items.Select(i => i.Name).Should().Contain("TAUGHT-FLD");
        taught.TaughtUses.Select(u => u.RuleId).Should().BeEquivalentTo(["shared-plus-inc", "local-pct-inc"]);
    }

    [Fact]
    public void TeachScanAdmitsOnlyGenuineParserFailuresAndSeparatesPreprocessorAndResolutionFailures()
    {
        _estate.Write("estate/PREPROC1.cbl",
            "++CONTROL 0",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. PREPROC1."),
            A("PROCEDURE DIVISION."),
            B("GOBACK."));
        _estate.Write("estate/PREPROC2.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. PREPROC2."),
            "       %ACTIVATE MAC1",
            A("PROCEDURE DIVISION."),
            B("GOBACK."));
        _estate.Write("estate/MISSING1.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. MISSING1."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            "++INCLUDE NOMEMBER",
            A("PROCEDURE DIVISION."),
            B("GOBACK."));
        _estate.Write("estate/DIALECT1.cbl",
            A("IDENTIFICATION DIVISION."),
            A("PROGRAM-ID. DIALECT1."),
            A("DATA DIVISION."),
            A("WORKING-STORAGE SECTION."),
            A("01  WS-X PIC X(4)."),
            A("PROCEDURE DIVISION."),
            B("SITEVERB WS-X."),
            B("GOBACK."));

        var scan = TeachScan.Run([Path.Combine(_estate.Root, "estate")], DialectRules.Empty);

        scan.PreprocessorSites.Select(s => (s.Program, s.Code))
            .Should().Equal(
                ("estate/PREPROC1.cbl", "unsupported-library-directive"),
                ("estate/PREPROC2.cbl", "unknown-library-directive"));
        scan.Programs.Single(p => p.Program == "estate/MISSING1.cbl").MissingCopybooks
            .Should().Equal("NOMEMBER");
        scan.Groups.Should().ContainSingle().Which.Should().Match<TeachGroup>(g =>
            g.Word == "SITEVERB" && g.Programs.SequenceEqual(new[] { "estate/DIALECT1.cbl" }));

        FailureClassifier.Classify("unsupported-library-directive").Should().Be(FailureCategory.Preprocessor);
        FailureClassifier.Classify("unknown-library-directive").Should().Be(FailureCategory.Preprocessor);
        FailureClassifier.Classify("missing-copybook").Should().Be(FailureCategory.Resolution);
        FailureClassifier.Classify("copy-cycle").Should().Be(FailureCategory.Resolution);
        FailureClassifier.Classify("unexpected-token").Should().Be(FailureCategory.Parser);
        FailureClassifier.Classify("unresolved-data-name").Should().Be(FailureCategory.Semantic);
        FailureClassifier.Classify("cics-unknown-option").Should().Be(FailureCategory.Semantic);
    }
}

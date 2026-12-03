using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Doctor;

// STARFORGE_TEACH picks how ./doctor.sh teach-parser run teaches: auto (default), review or off.
public sealed class DoctorTeachParserTests : IDisposable
{
    private readonly DoctorFixture _doctor = new();

    public DoctorTeachParserTests()
    {
        _doctor.AddCheckoutFile("Config/load-config.sh");
        _doctor.AddCheckoutFile("Config/ai-config.env.example");
        File.WriteAllText(Path.Join(_doctor.Root, "Config", "ai-config.local.env"),
            "AZURE_OPENAI_SERVICE_TYPE=GitHubCopilot\nAISETTINGS__MODELID=test-model\n");
        var program = Path.Join(_doctor.Root, "source", "estate", "PROG.cbl");
        Directory.CreateDirectory(Path.GetDirectoryName(program)!);
        File.WriteAllText(program, "       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n");
    }

    public void Dispose() => _doctor.Dispose();

    private IReadOnlyList<string> TeachCall() =>
        _doctor.Calls("dotnet").Should().ContainSingle(call => call.Contains("teach-parser")).Subject;

    [Theory]
    [InlineData(null, false, false)]
    [InlineData("auto", false, false)]
    [InlineData("review", true, false)]
    [InlineData("sometimes", true, true)]
    public void RunTeachesAutomaticallyUnlessReviewIsChosen(string? mode, bool review, bool warns)
    {
        if (mode is not null)
        {
            _doctor.Env["STARFORGE_TEACH"] = mode;
        }

        var result = _doctor.Run("teach-parser", "run");

        result.ShouldSucceed();
        var call = TeachCall();
        call.Contains("--review").Should().Be(review);
        DoctorFixture.After(call, "--source").Replace('\\', '/').Should().EndWith("/source");
        result.StdErr.Contains("STARFORGE_TEACH='sometimes' is not auto, review or off").Should().Be(warns);
    }

    [Fact]
    public void ShareNeedsNoAiSettingsAndPassesTheEstateForTheNameCheck()
    {
        File.Delete(Path.Join(_doctor.Root, "Config", "ai-config.local.env"));

        var result = _doctor.Run("teach-parser", "share", "copy-include", "--github");

        result.ShouldSucceed();
        var call = TeachCall();
        call.Should().ContainInOrder("teach-parser", "share", "--source").And.ContainInOrder("copy-include", "--github", "--rules");
    }

    [Fact]
    public void RektFull_OffersTeachBeforeIngest_AndSuggestsTeachParserWhenAiIsUnconfigured()
    {
        File.Delete(Path.Join(_doctor.Root, "Config", "ai-config.local.env"));
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        _doctor.Env["_PROGRAM_FACTS"] = "false";
        WriteProgram("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n       PROCEDURE DIVISION.\n           SITEVERB ARG1 END-SITEVERB.\n           STOP RUN.\n");

        var result = _doctor.Run("rekt-full");

        result.ShouldSucceed();
        var calls = _doctor.Calls("dotnet");
        var reportIdx = calls.ToList().FindIndex(c => c.Contains("teach-parser") && c.Contains("report"));
        var ingestIdx = calls.ToList().FindIndex(c => c.Contains("graph-ingest"));
        reportIdx.Should().BeGreaterThanOrEqualTo(0);
        ingestIdx.Should().BeGreaterThan(reportIdx);
        calls.Should().NotContain(c => c.Contains("teach-parser") && c.Contains("run"));
        result.StdOut.Should().Contain("Starforge could not read some COBOL syntax — teach it with: ./doctor.sh teach-parser")
            .And.Contain("No AI endpoint configured yet. Run ./doctor.sh setup, then: ./doctor.sh teach-parser")
            .And.Contain("Next: Starforge still has unread code")
            .And.Contain("./doctor.sh teach-parser && ./doctor.sh rekt-full");
    }

    [Fact]
    public void RektFull_TeachesAndReparsesBeforeSingleGraphIngest_WhenRulesAreSaved()
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        _doctor.Env["_PROGRAM_FACTS"] = "false";
        _doctor.Env["STARFORGE_TEST_TEACH_RULES_JSON"] = """
            {"version":1,"rules":[{"id":"stmt-siteverb","kind":"statement","word":"SITEVERB","end":"END-SITEVERB","effects":"none"}]}
            """;
        WriteProgram("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n       PROCEDURE DIVISION.\n           SITEVERB ARG1 END-SITEVERB.\n           STOP RUN.\n");

        var result = _doctor.Run("rekt-full");

        result.ShouldSucceed();
        var calls = _doctor.Calls("dotnet").ToList();
        var emits = calls.Select((call, idx) => (call, idx))
            .Where(x => x.call.Count > 1 && x.call[0] == DoctorFixture.StarforgeAssembly && x.call[1] == "emit")
            .Select(x => x.idx).ToList();
        var teachIdx = calls.FindIndex(c => c.Contains("teach-parser") && c.Contains("run"));
        var ingests = calls.Select((call, idx) => (call, idx)).Where(x => x.call.Contains("graph-ingest")).Select(x => x.idx).ToList();

        emits.Should().HaveCount(2);
        teachIdx.Should().BeGreaterThan(emits[0]).And.BeLessThan(emits[1]);
        ingests.Should().ContainSingle().Which.Should().BeGreaterThan(emits[1]);
        result.StdOut.Should().Contain("New rules saved; parsing again with them.")
            .And.NotContain("Next: Starforge still has unread code");
    }

    [Fact]
    public void RektFull_DoesNotSuggestTeachParser_WhenAllSyntaxWasReadAndOnlyCopybookIsMissing()
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        _doctor.Env["_PROGRAM_FACTS"] = "false";
        WriteProgram("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n           COPY MISSCOPY.\n       PROCEDURE DIVISION.\n           STOP RUN.\n");

        var result = _doctor.Run("rekt-full");

        result.ShouldSucceed();
        _doctor.Calls("dotnet").Should().NotContain(c => c.Contains("teach-parser") && c.Contains("run"));
        result.StdOut.Should().Contain("Starforge read all COBOL syntax (./doctor.sh teach-parser has nothing to teach).")
            .And.Contain("missing-copybooks.txt")
            .And.NotContain("Starforge could not read some code");
    }

    [Fact]
    public void RektFull_PointsToAssistedPreview_WhenAllSyntaxWasReadAndPlatformDependencyIsUnmapped()
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        _doctor.Env["_PROGRAM_FACTS"] = "false";
        WriteProgram("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n       DATA DIVISION.\n       WORKING-STORAGE SECTION.\n       01 WS-REC PIC X(8).\n       01 WS-KEY PIC X(8).\n       PROCEDURE DIVISION.\n           EXEC CICS READ FILE('ACCTFILE')\n               INTO(WS-REC) RIDFLD(WS-KEY) END-EXEC.\n           STOP RUN.\n");

        var result = _doctor.Run("rekt-full");

        result.ShouldSucceed();
        _doctor.Calls("dotnet").Should().NotContain(c => c.Contains("teach-parser") && c.Contains("run"));
        result.StdOut.Should().Contain("Starforge read all COBOL syntax (./doctor.sh teach-parser has nothing to teach).")
            .And.Contain("unmapped runtime/platform dependencies")
            .And.Contain("./doctor.sh convert-only --dry-run")
            .And.NotContain("Starforge could not read some code");
    }

    [Fact]
    public void RektFull_AppliesGitTrackedSharedDialectRulesWithoutPromptingOrLocalRulesFile()
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        _doctor.Env["_PROGRAM_FACTS"] = "false";
        var sharedPath = Path.Join(_doctor.Root, "contracts", "starforge-dialect.json");
        Directory.CreateDirectory(Path.GetDirectoryName(sharedPath)!);
        File.WriteAllText(sharedPath, """
            {
              "version": 1,
              "rules": [
                {
                  "id": "stmt-sharedverb",
                  "kind": "statement",
                  "word": "SHAREDVERB",
                  "end": "END-SHAREDVERB",
                  "effects": "none"
                }
              ]
            }
            """);
        WriteProgram("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. PROG.\n       PROCEDURE DIVISION.\n           SHAREDVERB ARG1 END-SHAREDVERB.\n           STOP RUN.\n");

        var result = _doctor.Run("rekt-full");

        result.ShouldSucceed();
        _doctor.Calls("dotnet").Should().NotContain(c => c.Contains("teach-parser") && c.Contains("run"));
        result.StdOut.Should().Contain("Starforge: using taught rules from contracts/starforge-dialect.json")
            .And.MatchRegex(@"Full\S*\s+estate/PROG\.cbl")
            .And.NotContain("Starforge could not read some code");
    }

    private void WriteProgram(string source) =>
        File.WriteAllText(Path.Join(_doctor.Root, "source", "estate", "PROG.cbl"), source);
}

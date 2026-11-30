using System.Text.Json.Nodes;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Doctor;

// Drives doctor.sh rekt-parse; Starforge and the evidence writer are the real CLIs.
public sealed class DoctorParserEngineTests : IDisposable
{
    private const string Program = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. PROG.
               DATA DIVISION.
               WORKING-STORAGE SECTION.
               COPY REAL.
               PROCEDURE DIVISION.
               MAIN-PARA.
                   CALL 'SUBPROG'.
                   GOBACK.
        """;

    private const string Subprogram = """
               IDENTIFICATION DIVISION.
               PROGRAM-ID. SUBPROG.
               PROCEDURE DIVISION.
                   GOBACK.
        """;

    private readonly DoctorFixture _doctor = new();

    public DoctorParserEngineTests()
    {
        _doctor.AddCheckoutFile("tools/preprocess-for-rekt.sh");
        Write("estate/PROG.cbl", Program + "\n");
        Write("estate/SUBPROG.cbl", Subprogram + "\n");
        Write("estate/copy/REAL.cpy", "       01 REAL-FIELD PIC X.\n");
        _doctor.Env["_REKT_PROGRAM_FILTER"] = "estate/PROG.cbl";
        _doctor.Env["_PROGRAM_FACTS"] = "false";
    }

    public void Dispose() => _doctor.Dispose();

    private string RektOutput => Path.Join(_doctor.Root, "output", "rekt");

    [Fact]
    public void Starforge_ParsesWithoutDocker_IntoTheRektOutputLayout()
    {
        var starforge = DoctorFixture.StarforgeAssembly;
        _doctor.Env["PARSER_ENGINE"] = "starforge";

        var result = _doctor.Run("rekt-parse");

        result.ShouldSucceed();
        result.StdOut.Should().Contain("Parser engine: starforge (PARSER_ENGINE)");
        _doctor.Calls("docker").Should().BeEmpty();
        _doctor.Calls("dotnet").Count(call => call[0] == starforge && call[1] == "emit").Should().Be(1);
        var export = JsonNode.Parse(File.ReadAllText(Path.Join(RektOutput, "estate/PROG.cbl-deps.json")))!;
        export["dependencyProducer"]!.GetValue<string>().Should().Be("starforge");
        export["dependencies"]!.AsArray().Select(dependency => dependency!["callTarget"]!["name"]!.GetValue<string>())
            .Should().Equal("REAL.cpy", "SUBPROG");
        var report = Path.Join(RektOutput, "estate/PROG.cbl.report");
        Directory.GetFiles(report, "*", SearchOption.AllDirectories)
            .Select(file => Path.GetRelativePath(report, file).Replace('\\', '/')).Order(StringComparer.Ordinal)
            .Should().Equal("cfg/cfg-PROG.cbl.json", "data_structures/PROG.cbl-data.json",
                "dependency-evidence.json", "flow_ast/flow-ast-PROG.cbl.json");
        var evidence = JsonNode.Parse(File.ReadAllText(Path.Join(report, "dependency-evidence.json")))!;
        evidence["relativePath"]!.GetValue<string>().Should().Be("estate/PROG.cbl");
        evidence["exportExitCode"]!.GetValue<int>().Should().Be(0);
        evidence["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty();
        evidence["coverage"]!.AsObject().Select(pair => pair.Value!.GetValue<string>()).Distinct().Should().Equal("complete");
        File.Exists(Path.Join(RektOutput, "estate/SUBPROG.cbl-deps.json")).Should().BeFalse("the filter selected PROG only");
        File.ReadAllText(Path.Join(RektOutput, ".work/parser-engine")).Should().Be("starforge\n");
        Directory.GetDirectories(Path.Join(RektOutput, ".work"), "starforge-*").Should().BeEmpty();
    }

    [Fact]
    public void InvalidEngine_FailsBeforeParsing()
    {
        _doctor.Env["PARSER_ENGINE"] = "java";

        var result = _doctor.Run("rekt-parse");

        result.ExitCode.Should().Be(1);
        result.StdErr.Should().Contain("PARSER_ENGINE must be starforge (got 'java').");
        _doctor.Calls("docker").Should().BeEmpty();
        Directory.Exists(RektOutput).Should().BeFalse();
    }

    [Theory]
    [InlineData(null)]
    [InlineData("rekt")]
    [InlineData("both")]
    public void UnsetOrRemovedEngine_ParsesWithStarforge(string? engine)
    {
        var starforge = DoctorFixture.StarforgeAssembly;
        if (engine is not null) _doctor.Env["PARSER_ENGINE"] = engine;

        var result = _doctor.Run("rekt-parse");

        result.ShouldSucceed();
        if (engine is null) result.StdOut.Should().NotContain("Java REKT parser was removed");
        else result.StdOut.Should().Contain("the Java REKT parser was removed; parsing with Starforge");
        _doctor.Calls("docker").Should().NotContain(call => call.Count > 0 && call[0] == "exec");
        _doctor.Calls("dotnet").Count(call => call[0] == starforge && call[1] == "emit").Should().Be(1);
        File.ReadAllText(Path.Join(RektOutput, ".work/parser-engine")).Should().Be("starforge\n");
    }

    [Fact]
    public void LooseRootProgram_EmitsAloneAndDoesNotResolveCopybooksFromAnEstateFolder()
    {
        Write("LOOSE.cbl", Program.Replace("PROG.", "LOOSE.", StringComparison.Ordinal) + "\n");
        _doctor.Env["_REKT_PROGRAM_FILTER"] = "LOOSE.cbl";

        var result = _doctor.Run("rekt-parse");

        result.ShouldSucceed();
        _doctor.Calls("dotnet").Where(call => call[0] == DoctorFixture.StarforgeAssembly && call[1] == "emit")
            .Should().ContainSingle().Which.Should().ContainInOrder("--scope", "top-level");
        var export = JsonNode.Parse(File.ReadAllText(Path.Join(RektOutput, "LOOSE.cbl-deps.json")))!;
        export["dependencies"]!.AsArray().Should().BeEmpty();
        export["dependencyDiagnostics"]!.AsArray().Select(d => d!.GetValue<string>()).Should().Contain("copy-unresolved:REAL");
    }

    [Fact]
    public void DclgenMemberWithDclExtension_ResolvesLikeACopybook()
    {
        Write("estate/DBPROG.cbl", """
                   IDENTIFICATION DIVISION.
                   PROGRAM-ID. DBPROG.
                   DATA DIVISION.
                   WORKING-STORAGE SECTION.
                       EXEC SQL INCLUDE MYDCL END-EXEC.
                   PROCEDURE DIVISION.
                       EXEC SQL SELECT ROW_KEY INTO :ROW-KEY FROM MYTAB END-EXEC.
                       GOBACK.
            """ + "\n");
        Write("estate/dcl/MYDCL.dcl", """
                   EXEC SQL DECLARE MYTAB TABLE
                   ( ROW_KEY CHAR(4) NOT NULL ) END-EXEC.
                   01 DCLMYTAB.
                      10 ROW-KEY PIC X(4).
            """ + "\n");
        _doctor.Env["_REKT_PROGRAM_FILTER"] = "estate/DBPROG.cbl";

        var result = _doctor.Run("rekt-parse");

        result.ShouldSucceed();
        var missing = Path.Join(RektOutput, "missing-copybooks.txt");
        (File.Exists(missing) ? File.ReadAllText(missing) : "").Should().NotContain("MYDCL");
        var export = JsonNode.Parse(File.ReadAllText(Path.Join(RektOutput, "estate/DBPROG.cbl-deps.json")))!;
        export["dependencies"]!.AsArray().Select(dependency => dependency!["callTarget"]!["name"]!.GetValue<string>())
            .Should().Contain("MYDCL.cpy");
        var evidence = JsonNode.Parse(File.ReadAllText(Path.Join(RektOutput, "estate/DBPROG.cbl.report/dependency-evidence.json")))!;
        evidence["unresolvedDiagnostics"]!.AsArray().Should().BeEmpty();
        File.Exists(Path.Join(RektOutput, "estate/DBPROG.cbl.report/parse-diagnostics.json")).Should().BeFalse();
    }

    private void Write(string relative, string text)
    {
        var path = Path.Join(_doctor.Root, "source", relative);
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, text);
    }
}

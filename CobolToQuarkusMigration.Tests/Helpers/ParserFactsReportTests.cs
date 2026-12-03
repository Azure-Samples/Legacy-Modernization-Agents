using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Threading;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.AI;
using ChatMessage = Microsoft.Extensions.AI.ChatMessage;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

[Collection("EnvironmentSensitive")]
public class ParserFactsReportTests : IDisposable
{
    private readonly string _root = Path.GetFullPath(Path.Combine(".test-artifacts", $"parser-facts-{Guid.NewGuid():N}"));
    private readonly string? _previousSwitch = Environment.GetEnvironmentVariable(ParserFactsReport.StepSwitch);
    private string SourceRoot => Path.Combine(_root, "source");
    private string Facts => Path.Combine(_root, "output", "rekt");

    [Fact]
    public void VerifiedEvidenceFillsTheReportSectionsAndMarksAiOnlyCopybooks()
    {
        var main = WriteVerifiedMain();
        var snapshot = ParserFactsReport.Load(SourceRoot, [main], Facts);

        var program = snapshot.Programs.Should().ContainSingle().Subject;
        program.Evidence.Should().Be(ParserFactsReport.Verified);
        program.Calls.Should().ContainSingle().Which.Should().Be(new ParserFact("CALL", "SUB", "", "parser"));
        program.Copybooks.Should().ContainSingle().Which.Name.Should().Be("BOOK");
        program.Data.Should().ContainSingle().Which.Should().Be(new ParserFact("SQL table", "ACCOUNTS", "SELECT", "parser"));

        var analyses = new[] { Analysis(main, "BOOK", "GUESSED") };
        var report = new StringBuilder();
        ParserFactsReport.AppendSections(report, snapshot, analyses);
        var text = report.ToString();

        text.Should().Contain("1 of 1 program(s) have verified parser evidence");
        text.Should().Contain("| MAIN.cbl | Not recorded | verified |");
        text.Should().Contain("| MAIN.cbl | CALL | SUB | parser |");
        text.Should().Contain("| MAIN.cbl | SQL table | ACCOUNTS | SELECT | parser |");
        text.Should().Contain("| MAIN.cbl | Copybook | BOOK |  | parser |");
        text.Should().Contain("| MAIN.cbl | Copybook | GUESSED |  | AI-inferred |");
        text.Should().NotContain("| MAIN.cbl | Copybook | BOOK |  | AI-inferred |");
        text.Should().Contain("### Batch Jobs (JCL)").And.Contain("### Gaps");
    }

    [Fact]
    public void ParserWarningsAreShownAsGaps()
    {
        var main = WriteVerifiedMain();
        var facts = new ProgramFacts
        {
            Basename = "MAIN.cbl", Stem = "MAIN", RelativePath = "MAIN.cbl", SourceHash = "", Confidence = FactConfidence.High,
            Summary = new ProgramSummary(),
            Warnings = ["parser-warning:Period assumed after PROGRAM-ID MAIN at MAIN.cbl line 2"],
        };
        File.WriteAllText(ProgramFactsArtifactLocator.GetFactsFilePath(Facts, "MAIN.cbl"), JsonSerializer.Serialize(facts));

        var program = ParserFactsReport.Load(SourceRoot, [main], Facts).Programs.Should().ContainSingle().Subject;

        program.Gaps.Should().Contain("Parser warning: Period assumed after PROGRAM-ID MAIN at MAIN.cbl line 2.");
    }

    [Fact]
    public void FallbackMapKeepsParserEdgesAndAddsAiEdgesOnlyForUnverifiedPrograms()
    {
        var main = WriteVerifiedMain();
        var other = Source("OTHER.cbl", "           COPY THING.");
        var snapshot = ParserFactsReport.Load(SourceRoot, [main, other], Facts);

        var map = ParserFactsReport.FallbackDependencyMap(snapshot,
            [Analysis(main, "BOOK", "GUESSED"), Analysis(other, "THING")], "OTHER.cbl: missing evidence");

        map.Dependencies.Where(d => d.SourceFile == "MAIN.cbl").Should().NotBeEmpty()
            .And.OnlyContain(d => d.Context == "parser");
        map.Dependencies.Should().NotContain(d => d.TargetFile == "GUESSED");
        map.Dependencies.Should().ContainSingle(d => d.SourceFile == "OTHER.cbl")
            .Which.Should().Match<DependencyRelationship>(d => d.TargetFile == "THING" && d.Context == "AI-inferred");
        map.EvidenceDiagnostics.Should().Contain(d => d.Contains("missing evidence", StringComparison.Ordinal));
    }

    [Fact]
    public async Task StaleEvidenceRunsTheParserForThatProgramAndReportsAFailedParse()
    {
        var main = WriteVerifiedMain();
        File.AppendAllText(main.FilePath, "\n           DISPLAY 'CHANGED'.");
        var requested = new List<string>();

        var snapshot = await ParserFactsReport.PrepareAsync(SourceRoot, [main], _root, (_, programs, _) =>
        {
            requested.AddRange(programs);
            return Task.FromResult<string?>("parser crashed");
        });

        requested.Should().Equal("MAIN.cbl");
        snapshot.Programs.Single().Evidence.Should().Be(ParserFactsReport.Stale);
        snapshot.Available.Should().BeFalse();
        var report = new StringBuilder();
        ParserFactsReport.AppendSections(report, snapshot, [Analysis(main, "BOOK")]);
        report.ToString().Should().Contain("Parser facts unavailable: Starforge parse failed: parser crashed.")
            .And.Contain("Source changed since the last parse")
            .And.Contain("| MAIN.cbl | BOOK | AI-inferred |");
        ParserFactsReport.PromptBlock(snapshot.Programs.Single()).Should().BeEmpty();
    }

    [Fact]
    public async Task CurrentEvidenceIsReusedWithoutParsing()
    {
        var main = WriteVerifiedMain();
        var calls = 0;

        var snapshot = await ParserFactsReport.PrepareAsync(SourceRoot, [main], _root, (_, _, _) =>
        {
            calls++;
            return Task.FromResult<string?>(null);
        });

        calls.Should().Be(0);
        snapshot.Available.Should().BeTrue();
    }

    [Fact]
    public async Task TheSwitchTurnsTheParseOffAndTheReportSaysSo()
    {
        var main = Source("MAIN.cbl", "           STOP RUN.");
        Environment.SetEnvironmentVariable(ParserFactsReport.StepSwitch, "off");
        var calls = 0;

        var snapshot = await ParserFactsReport.PrepareAsync(SourceRoot, [main], _root, (_, _, _) =>
        {
            calls++;
            return Task.FromResult<string?>(null);
        });

        calls.Should().Be(0);
        snapshot.Programs.Single().Evidence.Should().Be(ParserFactsReport.NotParsed);
        var report = new StringBuilder();
        ParserFactsReport.AppendSections(report, snapshot, []);
        report.ToString().Should().Contain("Parser facts unavailable: Parser step skipped: RE_PARSER_STEP=off.")
            .And.Contain("No parser evidence; run ./doctor.sh rekt-parse.");
    }

    [Fact]
    public async Task ProgramsOutsideSourceAreNotParsed()
    {
        var outside = Path.Combine(_root, "elsewhere");
        Directory.CreateDirectory(outside);
        Directory.CreateDirectory(SourceRoot);
        var path = Path.Combine(outside, "LOOSE.cbl");
        File.WriteAllText(path, "           STOP RUN.");
        var calls = 0;

        var snapshot = await ParserFactsReport.PrepareAsync(outside,
            [new CobolFile { FileName = "LOOSE.cbl", FilePath = path, Content = "" }], _root, (_, _, _) =>
            {
                calls++;
                return Task.FromResult<string?>(null);
            });

        calls.Should().Be(0);
        snapshot.Notes.Should().ContainSingle().Which.Should().Contain("LOOSE.cbl is not under source/");
    }

    [Fact]
    public async Task TheDoctorParseRunsWithTeachingOffAndNoInput()
    {
        Directory.CreateDirectory(_root);
        File.WriteAllText(Path.Combine(_root, "doctor.sh"),
            "printf '%s|%s|%s|' \"$1\" \"$STARFORGE_TEACH\" \"$_REKT_PROGRAM_FILTER\" > seen.txt\n" +
            "if read -r line; then echo input >> seen.txt; else echo eof >> seen.txt; fi\n");
        var previous = Environment.GetEnvironmentVariable("STARFORGE_TEACH");
        Environment.SetEnvironmentVariable("STARFORGE_TEACH", "auto");
        try
        {
            var failure = await ParserFactsReport.RunDoctorParseAsync(_root, ["est/A.cbl", "est/B.cbl"], CancellationToken.None);

            failure.Should().BeNull();
            File.ReadAllText(Path.Combine(_root, "seen.txt")).Trim().Should().Be("rekt-parse|off|est/A.cbl,est/B.cbl|eof");
        }
        finally
        {
            Environment.SetEnvironmentVariable("STARFORGE_TEACH", previous);
        }
    }

    [Fact]
    public void PromptBlockIsBoundedAndListsVerifiedFacts()
    {
        var main = WriteVerifiedMain();
        var block = ParserFactsReport.PromptBlock(ParserFactsReport.Load(SourceRoot, [main], Facts).Programs.Single());
        block.Should().Contain("verified against this source").And.Contain("- Calls: CALL SUB")
            .And.Contain("- SQL tables: ACCOUNTS (SELECT)").And.Contain("- Copybooks: BOOK");

        var big = new ParserProgram { Identity = "BIG.cbl", FilePath = "BIG.cbl", Evidence = ParserFactsReport.Verified, ReadStatus = "Full" };
        big.Data.AddRange(Enumerable.Range(0, 200).Select(i => new ParserFact("COBOL file", $"FILE{i:D3}-{new string('X', 40)}", "READ", "parser")));
        big.Calls.AddRange(Enumerable.Range(0, 200).Select(i => new ParserFact("CALL", $"PROG{i:D3}{new string('Y', 60)}", "", "parser")));
        var bounded = ParserFactsReport.PromptBlock(big);
        bounded.Length.Should().BeLessThanOrEqualTo(ParserFactsReport.PromptBudget);
        bounded.Should().Contain("(+188 more)");
    }

    [Fact]
    public async Task TheExtractorPromptCarriesTheParserFacts()
    {
        var client = new CapturingClient();
        var agent = new BusinessLogicExtractorAgent(client, NullLogger<BusinessLogicExtractorAgent>.Instance, "fake-model")
        {
            ParserFactsProvider = _ => "## Parser Facts (Starforge, verified against this source)\n- Calls: CALL SUB"
        };
        var file = new CobolFile { FileName = "MAIN.cbl", FilePath = "MAIN.cbl", Content = "       PROCEDURE DIVISION.\n           STOP RUN." };

        try { await agent.ExtractBusinessLogicAsync(file, new CobolAnalysis { FileName = "MAIN.cbl" }); }
        catch (InvalidOperationException) { }

        client.Prompts.Should().Contain(p => p.Contains("- Calls: CALL SUB", StringComparison.Ordinal));
    }

    private CobolFile WriteVerifiedMain()
    {
        var main = Source("MAIN.cbl", "           CALL 'SUB'.\n       COPY BOOK.\n           EXEC SQL SELECT 1 FROM ACCOUNTS END-EXEC.");
        var sub = Source("SUB.cbl", "           GOBACK.");
        var book = Source("BOOK.cpy", "       01 BOOK-RECORD PIC X.");
        var catalog = Source("catalog.cpy", "           EXEC SQL DECLARE ACCOUNTS TABLE (ID INTEGER) END-EXEC.");
        DependencyDefinition Definition(string kind, string name, CobolFile file) => new()
        {
            Kind = kind, Name = name, Path = file.FilePath, Sha256 = DependencyEvidenceFixture.Hash(file.FilePath)
        };
        var evidence = DependencyEvidenceFixture.Write(_root, SourceRoot, "MAIN.cbl",
            Definition("CALL", "SUB.cbl", sub), Definition("COPY", "BOOK.cpy", book), Definition("SQL_DECLARATION", "ACCOUNTS", catalog));
        var statement = JsonSerializer.SerializeToNode(DependencyEvidenceFixture.DialectStatement("EXEC_SQL", "SELECT"))!;
        statement["resourceBindings"] = new JsonArray(new JsonObject
        {
            ["kind"] = "SQL_RELATION",
            ["name"] = "ACCOUNTS",
            ["definitionScope"] = "explicit-sql-catalog",
            ["sourcePath"] = "/source/catalog.cpy",
            ["sourceSha256"] = DependencyEvidenceFixture.Hash(catalog.FilePath),
            ["definitionSyntax"] = new JsonObject
            {
                ["rule"] = "Dbs_declare_tableContext",
                ["children"] = new JsonArray(new JsonObject { ["token"] = "DECLARE" })
            }
        });
        DependencyEvidenceFixture.BindExport(_root, evidence, JsonSerializer.Serialize(new
        {
            callTarget = new { name = "MAIN.cbl" },
            dependencyDialectStatements = new[] { statement },
            dependencies = new object[]
            {
                new { dependencyKind = "CALL", callTarget = new { name = "SUB.cbl", programReferenceType = "STATIC" }, dependencies = Array.Empty<object>() },
                new { dependencyKind = "COPY", callTarget = new { name = "BOOK.cpy" }, dependencies = Array.Empty<object>() }
            }
        }));
        return main;
    }

    private static CobolAnalysis Analysis(CobolFile file, params string[] copybooks) => new()
    {
        FileName = file.FileName,
        FilePath = file.FilePath,
        CopybooksReferenced = copybooks.ToList()
    };

    private CobolFile Source(string relative, string content)
    {
        var path = Path.Combine(SourceRoot, relative);
        Directory.CreateDirectory(Path.GetDirectoryName(path)!);
        File.WriteAllText(path, content);
        return new CobolFile { FileName = Path.GetFileName(relative), FilePath = path, Content = content };
    }

    private sealed class CapturingClient : IChatClient
    {
        public List<string> Prompts { get; } = [];
        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            Prompts.AddRange(messages.Select(m => m.Text ?? ""));
            throw new InvalidOperationException("Tests must not call a model");
        }
        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(IEnumerable<ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default)
        {
            Prompts.AddRange(messages.Select(m => m.Text ?? ""));
            throw new InvalidOperationException("Tests must not call a model");
        }
        public object? GetService(Type serviceType, object? serviceKey = null) => null;
        public void Dispose() { }
    }

    public void Dispose()
    {
        Environment.SetEnvironmentVariable(ParserFactsReport.StepSwitch, _previousSwitch);
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}

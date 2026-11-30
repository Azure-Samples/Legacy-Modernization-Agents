using System.Globalization;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents;
using JavaCompileGate = CobolToQuarkusMigration.Helpers.JavaCompileGate;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Agents;

[Collection("EnvironmentSensitive")]
public sealed class ParityRepairAgentTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), $"parity-agent-{Guid.NewGuid():N}");
    private readonly string? _originalRoot = Environment.GetEnvironmentVariable("REPO_ROOT");

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public async Task Repair_UsesAuthoritativeRequestAndRequiresCompleteJsonResponse(bool validJson, bool normalEnd)
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Record.java");
        const string source = "       01 RECORD.\n          05 VALUE PIC 9 VALUE 1.";
        const string candidate = "public class Record { int value = 1; }";
        using var client = new ControlledClient(validJson
            ? JsonSerializer.Serialize(new Dictionary<string, string> { [path] = candidate })
            : "not a JSON object", normalEnd);
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "isolated-parity-model", new AppSettings());
        var result = await agent.RepairAsync(new("RECORD.cpy", "Java", source,
            new Dictionary<string, string> { [path] = "public class Record {}" },
            new ProgramParityResult { Program = "RECORD.cpy", Outcome = ParityOutcome.NotEvaluated }));
        if (validJson && normalEnd)
            result.Should().ContainSingle().Which.Should().Be(new KeyValuePair<string, string>(path, candidate));
        else
            result.Should().BeNull();
        using var request = JsonDocument.Parse(client.UserPrompt!);
        request.RootElement.GetProperty("Source").GetString().Should().Be(source);
        request.RootElement.GetProperty("Files").GetProperty(path).GetString().Should().Be("public class Record {}");
        client.SystemPrompt.Should().Contain("Never invent missing copybook fields");
        File.Exists(path).Should().BeFalse("the transport proposes code but cannot write files");
    }

    [Fact]
    public void Focus_SendsOnlyTheGapParagraphsFieldsAndMappedMethods()
    {
        var request = LedgerRequest("/out/Ledger.java");
        var full = JsonSerializer.Serialize(request);

        var focus = ParityRepairFocus.TryBuild(request, full, minimumTokens: 0, out _);

        focus.Should().NotBeNull();
        focus!.FocusedTokens.Should().BeLessThan(focus.FullTokens / 2);
        focus.Paragraphs.Should().BeEquivalentTo("APPLY-FEES", "MAIN-LOGIC");
        focus.FullMethods.Should().Equal("mainLogic");
        using var sent = JsonDocument.Parse(focus.Request);
        sent.RootElement.GetProperty("Mode").GetString().Should().Be("focused");
        sent.RootElement.GetProperty("Gaps").GetArrayLength().Should().Be(2);
        var excerpt = sent.RootElement.GetProperty("SourceExcerpt").GetString()!;
        excerpt.Should().Contain("APPLY-FEES.").And.Contain("MAIN-LOGIC.").And.Contain("05 WS-FEE-AMOUNT")
            .And.Contain("01 WS-TOTALS").And.Contain("--- lines ");
        excerpt.Should().NotContain("STEP-07.").And.NotContain("WS-OTHER").And.NotContain("WS-GRAND-TOTAL PIC");
        var view = sent.RootElement.GetProperty("Files").GetProperty("/out/Ledger.java").GetString()!;
        view.Should().Contain("grandTotal = 0;").And.Contain("public void step07() " + ParityRepairFocus.OmittedBody)
            .And.Contain("private int grandTotal;").And.Contain("package demo;");
        view.Should().NotContain("step07 work");
    }

    [Fact]
    public void Focus_FallsBackToWholeFilesForSmallPromptsOtherLanguagesAndCompileRepair()
    {
        var request = LedgerRequest("/out/Ledger.java");
        var full = JsonSerializer.Serialize(request);

        ParityRepairFocus.TryBuild(request, full, ParityRepairFocus.DefaultMinimumPromptTokens, out var small)
            .Should().BeNull();
        small.Should().Contain("small");
        ParityRepairFocus.TryBuild(request with { Language = "CSharp" }, full, 0, out _).Should().BeNull();
        ParityRepairFocus.TryBuild(request with { CompilerDiagnostics = [new("Ledger.java", 1, 1, "error", "x")] },
            full, 0, out _).Should().BeNull();
        ParityRepairFocus.TryBuild(request with { Evidence = request.Evidence with
            {
                Gaps = [new ParityGap { Axis = "file", Symbol = "Ledger.java", Kind = ParityGapKind.Missing }]
            } }, full, 0, out _).Should().BeNull();
    }

    [Fact]
    public void Focus_MergeReplacesAndAddsMembersAndRejectsUnsafeReplies()
    {
        const string original = """
            package demo;

            import java.util.List;

            public class Ledger {
                private int grandTotal;

                // MAIN-LOGIC
                public void mainLogic() {
                    grandTotal = 0;
                }

                public int total() {
                    return grandTotal;
                }
            }
            """;
        const string patch = """
            import java.math.BigDecimal;
            import java.util.List;

            private BigDecimal feeAmount = BigDecimal.ZERO;

            public void mainLogic() {
                grandTotal = 0;
                applyFees();
            }

            // APPLY-FEES
            void applyFees() {
                grandTotal += feeAmount.intValue();
            }
            """;
        var files = new Dictionary<string, string> { ["/out/Ledger.java"] = original, ["/out/Other.java"] = "class Other {}" };

        var merged = ParityRepairFocus.Merge(files, new Dictionary<string, string> { ["/out/Ledger.java"] = patch }, out _);

        merged.Should().NotBeNull();
        merged!["/out/Other.java"].Should().Be("class Other {}");
        var java = merged["/out/Ledger.java"];
        Regex.Matches(java, @"import java\.util\.List;").Should().ContainSingle();
        java.Should().Contain("import java.math.BigDecimal;").And.Contain("// MAIN-LOGIC")
            .And.Contain("    private BigDecimal feeAmount = BigDecimal.ZERO;")
            .And.Contain("        applyFees();").And.Contain("    void applyFees() {")
            .And.Contain("return grandTotal;");
        Regex.Matches(java, @"public void mainLogic\(\)").Should().ContainSingle();
        java.IndexOf("void applyFees", StringComparison.Ordinal).Should().BeGreaterThan(java.IndexOf("total()", StringComparison.Ordinal));
        ParityRepairFocus.ParsePrimaryType(java)!.Members.Select(m => m.Name).Should()
            .Equal("grandTotal", "mainLogic", "total", "feeAmount", "applyFees");
        JavaCompileGate.RejectCandidate(original, java, preserveAllTypes: true).Should().BeNull();

        ParityRepairFocus.Merge(files, new Dictionary<string, string> { ["/out/New.java"] = patch }, out _).Should().BeNull();
        ParityRepairFocus.Merge(files, new Dictionary<string, string>
            { ["/out/Ledger.java"] = "public int total() " + ParityRepairFocus.OmittedBody }, out _).Should().BeNull();
        ParityRepairFocus.Merge(files, new Dictionary<string, string>
            { ["/out/Ledger.java"] = "public int total() { return 1;" }, out _).Should().BeNull();
    }

    [Fact]
    public void Focus_MergeAddsAnOverloadWithOtherParameterTypesInsteadOfReplacingIt()
    {
        const string original = "package demo;\n\npublic class Poster {\n    private void post(int code) {\n        log(code);\n    }\n\n    void send(java.util.List<String> lines) {\n    }\n}\n";
        var files = new Dictionary<string, string> { ["/out/Poster.java"] = original };

        var merged = ParityRepairFocus.Merge(files, new Dictionary<string, string>
        {
            ["/out/Poster.java"] = "public void post(String text) {\n    log(text);\n}\n\nvoid send(List<String> lines) {\n    flush(lines);\n}"
        }, out _)!["/out/Poster.java"];

        merged.Should().Contain("private void post(int code)").And.Contain("log(code);")
            .And.Contain("public void post(String text)").And.Contain("flush(lines);");
        Regex.Matches(merged, @"void send\(").Should().ContainSingle("a qualified spelling of the same types replaces");
    }

    [Fact]
    public void Focus_MergeKeysFieldsByAllTheirVariables()
    {
        var files = new Dictionary<string, string>
        {
            ["/out/Pair.java"] = "package demo;\n\npublic class Pair {\n    private int a, b;\n}\n"
        };

        ParityRepairFocus.Merge(files, new Dictionary<string, string> { ["/out/Pair.java"] = "private int a = 5;" },
            out var reason).Should().BeNull("replacing the declaration would drop b");
        reason.Should().Contain("part of the field declaration");
        var merged = ParityRepairFocus.Merge(files, new Dictionary<string, string>
            { ["/out/Pair.java"] = "private int a = 5, b = 6;" }, out _)!["/out/Pair.java"];
        merged.Should().Contain("private int a = 5, b = 6;").And.NotContain("private int a, b;");
        ParityRepairFocus.ParsePrimaryType(merged)!.Members.Should().ContainSingle()
            .Which.Variables.Should().Equal("a", "b");
    }

    [Fact]
    public async Task Repair_AFocusedReplyWithAnInitializerBlockIsAskedAgainForWholeFiles()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Ledger.java");
        var request = LedgerRequest(path);
        var whole = request.Files[path].Replace("grandTotal = 0;", "grandTotal = 0;\n        applyFees();");
        using var client = new ScriptedClient(
            JsonSerializer.Serialize(new Dictionary<string, string> { [path] = "static {\n    System.loadLibrary(\"x\");\n}" }),
            JsonSerializer.Serialize(new Dictionary<string, string> { [path] = whole }));
        var settings = new AppSettings { ParityRepair = new ParityRepairSettings { FocusedPromptMinTokens = 0 } };
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "isolated-parity-model", settings);

        var result = await agent.RepairAsync(request);

        ParityRepairFocus.Merge(request.Files, new Dictionary<string, string> { [path] = "{ x(); }" }, out var reason)
            .Should().BeNull();
        reason.Should().Be(ParityRepairFocus.InitializerReply);
        client.UserPrompts.Should().HaveCount(2);
        JsonDocument.Parse(client.UserPrompts[0]).RootElement.GetProperty("Mode").GetString().Should().Be("focused");
        JsonDocument.Parse(client.UserPrompts[1]).RootElement.GetProperty("Source").GetString().Should().Be(request.Source);
        client.SystemPrompts[1].Should().NotContain("This request is focused");
        result.Should().ContainKey(path).WhoseValue.Should().Be(whole);
    }

    [Fact]
    public async Task Repair_SendsFocusedPromptForLargeProgramsAndReturnsMergedWholeFiles()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Ledger.java");
        var request = LedgerRequest(path);
        using var client = new ControlledClient(JsonSerializer.Serialize(new Dictionary<string, string>
        {
            [path] = "void applyFees() {\n    grandTotal += 1;\n}"
        }), normalEnd: true);
        var settings = new AppSettings { ParityRepair = new ParityRepairSettings { FocusedPromptMinTokens = 0 } };
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "isolated-parity-model", settings);

        var result = await agent.RepairAsync(request);

        client.SystemPrompt.Should().Contain("This request is focused");
        JsonDocument.Parse(client.UserPrompt!).RootElement.GetProperty("Mode").GetString().Should().Be("focused");
        result.Should().ContainKey(path);
        result![path].Should().StartWith("package demo;").And.Contain("grandTotal += 1;").And.Contain("public void step07()");
    }

    [Theory]
    [InlineData(null, false, "medium")]
    [InlineData("auto", false, "low")]
    [InlineData("high", false, "high")]
    [InlineData("medium", true, "low")]
    public async Task Repair_UsesConfiguredReasoningTierButCompileRepairKeepsComplexityTier(
        string? configured, bool compileRepair, string expectedEffort)
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Record.java");
        using var client = new ControlledClient(JsonSerializer.Serialize(new Dictionary<string, string>
            { [path] = "public class Record { int value = 1; }" }), normalEnd: true);
        var settings = new AppSettings { ModelProfile = new ModelProfileSettings { LowReasoningEffort = "low" } };
        if (configured is not null) settings.ParityRepair.ReasoningEffort = configured;
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "parity-codex", settings);

        await agent.RepairAsync(new("RECORD.cpy", "Java", "       01 RECORD.\n          05 VALUE PIC 9.",
            new Dictionary<string, string> { [path] = "public class Record {}" },
            new ProgramParityResult { Program = "RECORD.cpy", Outcome = ParityOutcome.NotEvaluated },
            CompilerDiagnostics: compileRepair ? [new("Record.java", 1, 1, "error", "x")] : null));

        client.ReasoningEffort.Should().Be(expectedEffort);
    }

    // A made-up ledger program: two gaps and many unrelated paragraphs and methods.
    private static ParityRepairRequest LedgerRequest(string javaPath)
    {
        var cobol = new StringBuilder();
        void Line(string text) => cobol.Append("       ").Append(text).Append('\n');
        Line("IDENTIFICATION DIVISION.");
        Line("PROGRAM-ID. LEDGER.");
        Line("DATA DIVISION.");
        Line("WORKING-STORAGE SECTION.");
        Line("01 WS-TOTALS.");
        Line("   05 WS-GRAND-TOTAL PIC 9(7).");
        Line("   05 WS-FEE-AMOUNT PIC 9(5).");
        Line("01 WS-OTHER PIC X.");
        Line("PROCEDURE DIVISION.");
        Line("MAIN-LOGIC.");
        Line("    PERFORM APPLY-FEES");
        Line("    STOP RUN.");
        Line("APPLY-FEES.");
        Line("    ADD WS-FEE-AMOUNT TO WS-GRAND-TOTAL.");
        var java = new StringBuilder("package demo;\n\nimport java.util.List;\n\npublic class Ledger {\n    private int grandTotal;\n\n");
        java.Append("    // MAIN-LOGIC\n    public void mainLogic() {\n        grandTotal = 0;\n    }\n");
        for (var i = 1; i <= 40; i++)
        {
            var step = i.ToString("00", CultureInfo.InvariantCulture);
            Line($"STEP-{step}.");
            for (var k = 0; k < 6; k++) Line($"    MOVE {k} TO WS-OTHER *> step{step} work line {k}");
            java.Append($"\n    public void step{step}() {{\n");
            for (var k = 0; k < 6; k++) java.Append($"        System.out.println(\"step{step} work line {k}\");\n");
            java.Append("    }\n");
        }
        java.Append("}\n");
        var evidence = new ProgramParityResult
        {
            Program = "LEDGER.cbl",
            Outcome = ParityOutcome.Evaluated,
            Score = 0.5,
            Gaps =
            [
                new ParityGap { Axis = "procedures", Symbol = "APPLY-FEES", Kind = ParityGapKind.Missing },
                new ParityGap { Axis = "dataFields", Symbol = "WS-FEE-AMOUNT", Kind = ParityGapKind.Missing },
            ],
        };
        return new ParityRepairRequest("LEDGER.cbl", "Java", cobol.ToString(),
            new Dictionary<string, string> { [javaPath] = java.ToString() }, evidence);
    }

    private sealed class ControlledClient(string response, bool normalEnd) : IChatClient
    {
        public string? SystemPrompt { get; private set; }
        public string? UserPrompt { get; private set; }
        public string? ReasoningEffort { get; private set; }

        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            SystemPrompt = messages.First().Text;
            UserPrompt = messages.Last().Text;
            ReasoningEffort = options?.AdditionalProperties?.TryGetValue("reasoning_effort", out var effort) == true
                ? effort?.ToString() : null;
            return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, response))
                { FinishReason = normalEnd ? ChatFinishReason.Stop : ChatFinishReason.Length });
        }

        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(IEnumerable<ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default) => throw new NotSupportedException();
        public object? GetService(Type serviceType, object? serviceKey = null) => null;
        public void Dispose() { }
    }

    // Answers each call with the next scripted reply and records every prompt it was sent.
    private sealed class ScriptedClient(params string[] responses) : IChatClient
    {
        private int _next;
        public List<string> SystemPrompts { get; } = [];
        public List<string> UserPrompts { get; } = [];

        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default)
        {
            lock (UserPrompts)
            {
                SystemPrompts.Add(messages.First().Text);
                UserPrompts.Add(messages.Last().Text);
                var reply = responses[Math.Min(_next++, responses.Length - 1)];
                return Task.FromResult(new ChatResponse(new ChatMessage(ChatRole.Assistant, reply))
                    { FinishReason = ChatFinishReason.Stop });
            }
        }

        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(IEnumerable<ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default) => throw new NotSupportedException();
        public object? GetService(Type serviceType, object? serviceKey = null) => null;
        public void Dispose() { }
    }

    public void Dispose()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _originalRoot);
        if (Directory.Exists(_root)) Directory.Delete(_root, true);
    }
}

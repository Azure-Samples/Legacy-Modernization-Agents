using System.Globalization;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Helpers;
using ChatMessage = Microsoft.Extensions.AI.ChatMessage;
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

    // REPO_ROOT counts only when the folder exists; otherwise metrics and learned limits land in the test's bin folder.
    public ParityRepairAgentTests() => Directory.CreateDirectory(_root);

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

    [Fact]
    public async Task Repair_OverAKnownLimitIsSplitIntoBatchesThatEachFitAndABatchIsSentAlone()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Ledger.java");
        var request = TwoParagraphRequest(path, out var paragraphTokens);
        var window = await WindowBetweenOneAndBothGapsAsync(request, paragraphTokens);
        using var client = new ScriptedClient(JsonSerializer.Serialize(new Dictionary<string, string>
            { [path] = "void applyFees() {\n    grandTotal += 1;\n}" }));
        var settings = new AppSettings { AISettings = new AISettings { ModelId = "batch-model", ContextWindowSize = window } };
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "batch-model", settings);

        var plan = (await agent.Invoking(a => a.RepairAsync(request)).Should().ThrowAsync<RepairBatchesRequiredException>()).Which;

        client.UserPrompts.Should().BeEmpty("the whole prompt is known not to fit");
        plan.TooLarge.Should().BeEmpty();
        plan.Batches.Select(batch => string.Join(",", batch)).Should()
            .BeEquivalentTo("procedures|APPLY-FEES", "procedures|POST-INTEREST");

        using var run = AiLoopEvents.BeginRun(424291, "standard", "Java", _root);
        var result = await agent.RepairAsync(request with { Batch = new RepairBatch(1, 2, ["procedures|POST-INTEREST"]) });

        var sent = client.UserPrompts.Should().ContainSingle().Subject;
        sent.Should().Contain("batch 1/2").And.Contain("interest line").And.NotContain("fee line");
        client.SystemPrompts.Single().Should().Contain("This request is one batch of a larger repair");
        result.Should().ContainKey(path).WhoseValue.Should().Contain("grandTotal += 1;").And.Contain("public void mainLogic()");
        File.ReadAllLines(Path.Combine(_root, "output", ".metrics", "424291.jsonl"))
            .Select(line => JsonDocument.Parse(line).RootElement)
            .Where(e => e.GetProperty("event").GetString() == AiLoopEvents.LlmCall)
            .Should().ContainSingle().Which.GetProperty("context").GetString().Should().Be("LEDGER.cbl batch 1/2");
    }

    [Fact]
    public async Task Repair_AGapTooLargeEvenAloneIsReportedAndNeverSent()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var request = TwoParagraphRequest(Path.Combine(_root, "Ledger.java"), out _);
        using var client = new ScriptedClient("{}");
        var settings = new AppSettings { AISettings = new AISettings { ModelId = "tiny-model", ContextWindowSize = 1_000 } };

        var plan = (await ParityRepairAgent.Create(null, client, NullLogger.Instance, "tiny-model", settings)
            .Invoking(a => a.RepairAsync(request)).Should().ThrowAsync<RepairBatchesRequiredException>()).Which;

        plan.Batches.Should().BeEmpty();
        plan.TooLarge.Should().BeEquivalentTo("procedures|APPLY-FEES", "procedures|POST-INTEREST");
        client.UserPrompts.Should().BeEmpty();
    }

    [Fact]
    public async Task Repair_ALimitStatedInARejectionIsUsedByTheNextCallAndTheNextRun()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var request = TwoParagraphRequest(Path.Combine(_root, "Ledger.java"), out var paragraphTokens);
        var window = await WindowBetweenOneAndBothGapsAsync(request, paragraphTokens);
        using var run = AiLoopEvents.BeginRun(424292, "standard", "Java", _root);
        var rejected = 0;
        using var rejecting = new ThrowingClient(() =>
        {
            rejected++;
            return new InvalidOperationException(string.Create(CultureInfo.InvariantCulture,
                $"Request exceeds the model's prompt budget after reserving output ({window + 5_000} tokens; limit {window})."));
        });

        var plan = (await ParityRepairAgent.Create(null, rejecting, NullLogger.Instance, "learning-model", new AppSettings())
            .Invoking(a => a.RepairAsync(request)).Should().ThrowAsync<RepairBatchesRequiredException>()).Which;

        rejected.Should().Be(1);
        plan.Batches.Should().HaveCount(2);
        using var next = new ScriptedClient("{}");
        await ParityRepairAgent.Create(null, next, NullLogger.Instance, "learning-model", new AppSettings())
            .Invoking(a => a.RepairAsync(request)).Should().ThrowAsync<RepairBatchesRequiredException>();
        next.UserPrompts.Should().BeEmpty("the stated limit is already known");

        // A new process reads what this run saved; a configured size still wins over it.
        LearnedModelLimits.ForgetLoaded();
        File.Exists(LearnedModelLimits.StorePath()).Should().BeTrue();
        var learned = ContextWindowBudget.For(new AppSettings(), "learning-model", "Azure OpenAI");
        (learned.SendLimitTokens, learned.IsKnownLimit).Should().Be((window, true));
        ContextWindowBudget.For(new AppSettings { AISettings = new AISettings { ContextWindowSize = 50_000 } },
            "learning-model", "Azure OpenAI").SendLimitTokens.Should().Be(50_000);
    }

    [Fact]
    public async Task CompileRepair_OfAFileOverTheLimitSendsOneMemberGroupPerCallAndMovesOnWhenItIsNotKept()
    {
        Environment.SetEnvironmentVariable("REPO_ROOT", _root);
        var path = Path.Combine(_root, "Ledger.java");
        var java = new StringBuilder("package demo;\n\npublic class Ledger {\n    private int total;\n");
        foreach (var name in new[] { "alpha", "beta" })
        {
            java.Append($"\n    public void {name}() {{\n");
            for (var k = 0; k < 200; k++) java.Append($"        total += {k}; // {name} line {k}.\n");
            java.Append("    }\n");
        }
        java.Append("}\n");
        var lines = java.ToString().Split('\n');
        int LineOf(string text) => Array.FindIndex(lines, line => line.Contains(text, StringComparison.Ordinal)) + 1;
        var request = new ParityRepairRequest("LEDGER.cbl", "Java", "", new Dictionary<string, string> { [path] = java.ToString() },
            new ProgramParityResult { Program = "LEDGER.cbl", Outcome = ParityOutcome.NotEvaluated },
            CompilerDiagnostics:
            [
                new(path, LineOf("alpha line 3."), 9, "error", "cannot find symbol: helperA"),
                new(path, LineOf("beta line 7."), 9, "error", "cannot find symbol: helperB"),
            ]);
        using var probe = new ScriptedClient("{}");
        await ParityRepairAgent.Create(null, probe, NullLogger.Instance, "probe-model", new AppSettings()).RepairAsync(request);
        var whole = ContextWindowBudget.EstimateTokens(probe.SystemPrompts.Single(), probe.UserPrompts.Single());
        var bodyTokens = ContextWindowBudget.EstimateTokens(lines.Where(line => line.Contains("alpha line")).Select(line => line + "\n").ToArray());
        // One method body fits; the whole file, or both bodies, does not.
        var settings = new AppSettings { AISettings = new AISettings
        {
            ModelId = "compile-model",
            ContextWindowSize = (int)Math.Ceiling((whole - bodyTokens / 2.0) / (1 - ContextWindowBudget.SafetyMargin)),
        } };
        using var client = new ScriptedClient(JsonSerializer.Serialize(new Dictionary<string, string>
            { [path] = "public void alpha() {\n    total = 1;\n}" }));
        var agent = ParityRepairAgent.Create(null, client, NullLogger.Instance, "compile-model", settings);

        var first = await agent.RepairAsync(request);
        await agent.RepairAsync(request with { PreviousAttempt = "the build still failed" });

        var sent = client.UserPrompts.Select(p => JsonDocument.Parse(p).RootElement).ToList();
        sent.Should().HaveCount(2).And.OnlyContain(p => p.GetProperty("Mode").GetString() == "focused-compile"
            && p.GetProperty("CompilerDiagnostics").GetArrayLength() == 1);
        sent.Select(p => p.GetProperty("Batch").GetString()).Should().Equal("batch 1/2", "batch 2/2");
        sent[0].GetProperty("Files").GetProperty(path).GetString().Should().Contain("alpha line 3.")
            .And.NotContain("beta line 7.").And.Contain("public void beta() " + ParityRepairFocus.OmittedBody);
        sent[1].GetProperty("Files").GetProperty(path).GetString().Should().Contain("beta line 7.").And.NotContain("alpha line 3.");
        first.Should().ContainKey(path).WhoseValue.Should().Contain("total = 1;").And.Contain("beta line 7.")
            .And.NotContain("alpha line 3.");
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

    // The input limit at which each one-gap batch fits but the whole repair prompt does not.
    private static async Task<int> WindowBetweenOneAndBothGapsAsync(ParityRepairRequest request, int paragraphTokens)
    {
        using var probe = new ScriptedClient("{}");
        await ParityRepairAgent.Create(null, probe, NullLogger.Instance, "probe-model", new AppSettings()).RepairAsync(request);
        var whole = ContextWindowBudget.EstimateTokens(probe.SystemPrompts.Single(), probe.UserPrompts.Single());
        return (int)Math.Ceiling((whole - paragraphTokens / 2.0) / (1 - ContextWindowBudget.SafetyMargin));
    }

    // Two missing paragraphs, each a large share of the prompt, in an otherwise small program.
    private static ParityRepairRequest TwoParagraphRequest(string javaPath, out int paragraphTokens)
    {
        var cobol = new StringBuilder();
        void Line(string text) => cobol.Append("       ").Append(text).Append('\n');
        Line("IDENTIFICATION DIVISION.");
        Line("PROGRAM-ID. LEDGER.");
        Line("DATA DIVISION.");
        Line("WORKING-STORAGE SECTION.");
        Line("01 WS-GRAND-TOTAL PIC 9(7).");
        Line("PROCEDURE DIVISION.");
        Line("MAIN-LOGIC.");
        Line("    PERFORM APPLY-FEES");
        Line("    PERFORM POST-INTEREST");
        Line("    STOP RUN.");
        var before = cobol.Length;
        Line("APPLY-FEES.");
        for (var k = 0; k < 250; k++) Line($"    ADD 1 TO WS-GRAND-TOTAL *> fee line {k}");
        paragraphTokens = ContextWindowBudget.EstimateTokens(cobol.ToString()[before..]);
        Line("POST-INTEREST.");
        for (var k = 0; k < 250; k++) Line($"    ADD 2 TO WS-GRAND-TOTAL *> interest line {k}");
        const string java = "package demo;\n\npublic class Ledger {\n    private int grandTotal;\n\n"
            + "    // MAIN-LOGIC\n    public void mainLogic() {\n        grandTotal = 0;\n    }\n}\n";
        var evidence = new ProgramParityResult
        {
            Program = "LEDGER.cbl",
            Outcome = ParityOutcome.Evaluated,
            Score = 0.5,
            Gaps =
            [
                new ParityGap { Axis = "procedures", Symbol = "APPLY-FEES", Kind = ParityGapKind.Missing },
                new ParityGap { Axis = "procedures", Symbol = "POST-INTEREST", Kind = ParityGapKind.Missing },
            ],
        };
        return new ParityRepairRequest("LEDGER.cbl", "Java", cobol.ToString(),
            new Dictionary<string, string> { [javaPath] = java }, evidence);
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

    private sealed class ThrowingClient(Func<Exception> failure) : IChatClient
    {
        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default) => throw failure();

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

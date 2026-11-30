#nullable enable
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Threading.Tasks;
using CobolToQuarkusMigration.Helpers;
using McpChatWeb.Services;
using Microsoft.Extensions.Logging.Abstractions;
using Xunit;

namespace McpChatWeb.Tests.Modernization;

// Every number shown as tokens must be one a provider reported. Runs, agents and models here are made up.
public sealed class TokenUsageReaderTests : IDisposable
{
    private readonly string _root = Path.Combine(Directory.GetCurrentDirectory(), ".token-usage-" + Guid.NewGuid().ToString("N"));
    private static readonly DateTime Now = new(2026, 1, 7, 12, 0, 0, DateTimeKind.Utc); // a Wednesday

    public TokenUsageReaderTests()
    {
        Directory.CreateDirectory(Path.Combine(_root, "output", ".metrics", "usage"));
        File.WriteAllText(Path.Combine(_root, "doctor.sh"), "#!/usr/bin/env bash\n");
    }

    public void Dispose()
    {
        try { Directory.Delete(_root, recursive: true); } catch (IOException) { }
    }

    private TokenUsageReader Reader() => new(NullLogger<TokenUsageReader>.Instance, _root);

    private string Metrics(string relative) => Path.Combine(_root, "output", ".metrics", relative);

    private static string Line(object value) => JsonSerializer.Serialize(value);

    private static string Started(DateTime ts) =>
        Line(new { ts = ts.ToString("o"), @event = "run_started", targetLanguage = "csharp", mode = "conversion" });

    private static string Finished(DateTime ts, string status = "completed") =>
        Line(new { ts = ts.ToString("o"), @event = "run_finished", status });

    // New-format lines always carry cacheReadTokens (possibly null); older ones never had the field.
    private static string Call(DateTime ts, string agent, long? input, long? output, bool success = true, bool older = false,
        string model = "model-a", long? cacheRead = null, double? cost = null, long? nanoAiu = null, string? session = null,
        int promptChars = 100, int responseChars = 10, string? provider = null, string? outcome = null, string? error = null)
    {
        var line = new Dictionary<string, object?>
        {
            ["ts"] = ts.ToString("o"), ["event"] = "llm_call", ["agent"] = agent, ["model"] = model, ["success"] = success,
            ["promptChars"] = promptChars, ["responseChars"] = responseChars, ["inputTokens"] = input, ["outputTokens"] = output,
        };
        if (!older)
        {
            line["cacheReadTokens"] = cacheRead;
            line["cost"] = cost;
            line["nanoAiu"] = nanoAiu;
        }
        if (session is not null) line["session"] = session;
        if (provider is not null) line["provider"] = provider;
        if (outcome is not null) line["outcome"] = outcome;
        if (error is not null) line["error"] = error;
        return Line(line);
    }

    private void Write(string relative, params string[] lines) => File.WriteAllLines(Metrics(relative), lines);

    [Fact]
    public async Task CallsWithoutTokensAreCountedApartAndNeverAsZero()
    {
        Write("7.jsonl",
            Started(Now.AddHours(-2)),
            Call(Now.AddHours(-2), "AgentA", 100, 20, cacheRead: 60, cost: 1, nanoAiu: 1_500_000_000),
            Call(Now.AddHours(-2), "AgentA", 300, 50, cost: 0.5, nanoAiu: 1_000_000_000),
            Call(Now.AddHours(-1), "AgentB", null, null, promptChars: 4000, responseChars: 800),
            Call(Now.AddHours(-1), "AgentB", null, null, success: false, older: true, promptChars: 2000, responseChars: 0),
            "{ not json",
            Finished(Now.AddHours(-1)));

        var report = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);

        Assert.Equal(4, report.Totals.Calls);
        Assert.Equal(2, report.Totals.CallsWithTokens);
        Assert.Equal(400, report.Totals.InputTokens);
        Assert.Equal(70, report.Totals.OutputTokens);
        Assert.Equal(470, report.Totals.TotalTokens);
        Assert.Equal(60, report.Totals.CacheReadTokens);
        Assert.Null(report.Totals.ReasoningTokens);
        Assert.Equal(1.5, report.Totals.Cost);
        Assert.Equal(2.5, report.Totals.AiCredits);
        Assert.Equal(new TokenUsageCoverage(2, 1, 0, 1, 0, 0, 6000, 800), report.Coverage);
        var agentB = Assert.Single(report.ByAgent, a => a.Agent == "AgentB");
        Assert.Equal(0, agentB.CallsWithTokens);
        Assert.Null(agentB.Mean);
        Assert.Null(agentB.P50);
        var run = Assert.Single(report.ByRun);
        Assert.Equal(("7", "conversion", "completed", "csharp", 2), (run.RunId, run.Kind, run.Status, run.TargetLanguage, run.CallsWithoutTokens));
    }

    [Fact]
    public async Task RejectedPromptsAreKeptApartFromCallsWithoutACount()
    {
        Write("6.jsonl", Started(Now.AddHours(-2)),
            Call(Now.AddHours(-2), "RepairAgent", 100, 20),
            // Recorded before "rejected" existed: a failure with no answer and no count.
            Call(Now.AddHours(-2), "RepairAgent", null, null, success: false, promptChars: 950, responseChars: 0,
                outcome: "failed", error: "InvalidOperationException"),
            Call(Now.AddHours(-1), "RepairAgent", null, null, success: false, promptChars: 900, responseChars: 0,
                outcome: "rejected", error: "InvalidOperationException"),
            Line(new Dictionary<string, object?>
            {
                ["ts"] = Now.AddHours(-1).ToString("o"), ["event"] = "llm_call_skipped", ["agent"] = "RepairAgent",
                ["reason"] = "prompt-too-large", ["estimatedTokens"] = 5000, ["limitTokens"] = 4000,
            }));

        var report = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);

        Assert.Equal((3, 1, 1), (report.Totals.Calls, report.Totals.CallsWithTokens, report.Totals.RejectedCalls));
        Assert.Equal(new TokenUsageCoverage(1, 0, 1, 0, 1, 1, 950, 0), report.Coverage);
        var run = Assert.Single(report.ByRun);
        Assert.Equal((1, 1), (run.CallsWithoutTokens, run.RejectedCalls));
        var agent = Assert.Single(report.ByAgent);
        Assert.Equal((1, 1), (agent.CallsWithoutTokens, agent.RejectedCalls));
        var bucket = report.Buckets.Day[^1];
        Assert.Equal((3, 1, 1), (bucket.Calls, bucket.CallsWithoutTokens, bucket.RejectedCalls));
    }

    [Fact]
    public async Task RunsAndAgentsListTheAiServiceAndOlderLinesListNone()
    {
        Write("7.jsonl", Started(Now.AddHours(-2)),
            Call(Now.AddHours(-2), "AgentA", 10, 1, provider: "GitHub Copilot"),
            Call(Now.AddHours(-2), "AgentA", 10, 1, provider: "GitHub Copilot"),
            Call(Now.AddHours(-2), "AgentA", 10, 1, provider: "Azure OpenAI"));
        Write("8.jsonl", Started(Now.AddHours(-1)), Call(Now.AddHours(-1), "AgentOld", 5, 1, older: true));
        Write("usage/teach.jsonl", Call(Now.AddMinutes(-5), "ParserTeachAgent", 30, 3, session: "t1", provider: "Azure OpenAI"));

        var report = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);

        Assert.Equal(new[] { "GitHub Copilot", "Azure OpenAI" }, report.ByRun.Single(r => r.RunId == "7").Providers);
        Assert.Empty(report.ByRun.Single(r => r.RunId == "8").Providers);
        Assert.Equal(new[] { "Azure OpenAI" }, report.ByRun.Single(r => r.RunId == "teach:t1").Providers);
        Assert.Equal(new[] { "GitHub Copilot", "Azure OpenAI" }, report.ByAgent.Single(a => a.Agent == "AgentA").Providers);
        Assert.Empty(report.ByAgent.Single(a => a.Agent == "AgentOld").Providers);
    }

    [Fact]
    public async Task WorkIsSplitIntoParserCodeAndPortalForTheWindow()
    {
        Write("7.jsonl", Started(Now.AddHours(-2)), Call(Now.AddHours(-2), "AgentA", 100, 20),
            Call(Now.AddHours(-2), "AgentA", null, null), Call(Now.AddDays(-20), "AgentA", 1000, 1000));
        Write("usage/teach.jsonl", Call(Now.AddMinutes(-5), "ParserTeachAgent", 30, 3, session: "t1"));
        Write("usage/chat.jsonl", Call(Now.AddMinutes(-4), "PortalChat", 7, 2));
        Write("usage/prompt-studio.jsonl", Call(Now.AddMinutes(-3), "PromptScorer", 5, 1));

        var report = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);

        Assert.Equal(new[]
        {
            new TokenUsageArea("parser", 1, 1, 33),
            new TokenUsageArea("code", 2, 1, 120),
            new TokenUsageArea("portal", 2, 2, 15),
        }, report.ByArea);
        var none = await Reader().GetReportAsync("24h", "teach:t1", 0, nowUtc: Now);
        Assert.Equal(new[] { 1, 0, 0 }, none.ByArea.Select(a => a.Calls));
    }

    [Fact]
    public async Task PerAgentPercentilesUseOnlyCallsThatReportedTokens()
    {
        var lines = Enumerable.Range(1, 10).Select(i => Call(Now.AddMinutes(-i), "AgentA", i * 10 - 5, 5,
            model: i % 3 == 0 ? "model-b" : "model-a")).ToList();
        lines.Add(Call(Now.AddMinutes(-1), "AgentA", null, null));
        Write("8.jsonl", [Started(Now.AddHours(-1)), .. lines]);

        var agent = Assert.Single((await Reader().GetReportAsync("24h", null, 0, nowUtc: Now)).ByAgent);

        Assert.Equal((11, 10), (agent.Calls, agent.CallsWithTokens));
        Assert.Equal(55, agent.Mean);
        Assert.Equal(50, agent.P50);
        Assert.Equal(100, agent.P95);
        Assert.Equal(100, agent.Max);
        Assert.Equal(new[] { "model-a", "model-b" }, agent.Models);
    }

    [Fact]
    public async Task BucketsFollowTheClientsClockAndWeeksStartOnMonday()
    {
        // Sunday 23:30 UTC is already Monday 00:30 one hour east of UTC.
        var sundayLate = new DateTime(2026, 1, 4, 23, 30, 0, DateTimeKind.Utc);
        Write("9.jsonl", Started(sundayLate), Call(sundayLate, "AgentA", 10, 2), Call(Now.AddMinutes(-30), "AgentA", 7, 1));

        var utc = await Reader().GetReportAsync("30d", null, 0, nowUtc: Now);
        var east = await Reader().GetReportAsync("30d", null, 60, nowUtc: Now);

        Assert.Equal(TokenUsageReader.HourBuckets, utc.Buckets.Hour.Count);
        Assert.Equal(TokenUsageReader.DayBuckets, utc.Buckets.Day.Count);
        Assert.Equal(TokenUsageReader.WeekBuckets, utc.Buckets.Week.Count);
        Assert.Equal(new DateTime(2026, 1, 4, 0, 0, 0, DateTimeKind.Utc), utc.Buckets.Day.Single(b => b.InputTokens == 10).Start);
        Assert.Equal(new DateTime(2026, 1, 4, 23, 0, 0, DateTimeKind.Utc), east.Buckets.Day.Single(b => b.InputTokens == 10).Start);
        Assert.Equal(new DateTime(2025, 12, 29, 0, 0, 0, DateTimeKind.Utc), utc.Buckets.Week.Single(b => b.InputTokens == 10).Start);
        Assert.Equal(DayOfWeek.Monday, utc.Buckets.Week[^1].Start.DayOfWeek);
        Assert.Equal(17, east.Buckets.Week[^1].InputTokens); // both calls fall in the client's week of Monday 5 January
        Assert.Equal(new DateTime(2026, 1, 7, 11, 0, 0, DateTimeKind.Utc), utc.Buckets.Hour.Single(b => b.InputTokens == 7).Start);
        Assert.Equal(Now.AddHours(-47).AddMinutes(-Now.Minute), utc.Buckets.Hour[0].Start);
    }

    [Fact]
    public async Task TheWindowLimitsTotalsAndTablesButTheChartKeepsItsOwnRange()
    {
        Write("10.jsonl", Started(Now.AddDays(-10)), Call(Now.AddDays(-10), "AgentOld", 500, 50),
            Call(Now.AddHours(-3), "AgentNew", 20, 2));

        var week = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);
        var month = await Reader().GetReportAsync("30d", null, 0, nowUtc: Now);

        Assert.Equal(22, week.Totals.TotalTokens);
        Assert.Equal(new[] { "AgentNew" }, week.ByAgent.Select(a => a.Agent));
        Assert.Equal(572, month.Totals.TotalTokens);
        Assert.Equal(572, week.Buckets.Day.Sum(b => b.InputTokens + b.OutputTokens));
        Assert.Equal(Now.AddDays(-10), week.FirstCallAt);
        await Assert.ThrowsAsync<ArgumentException>(() => Reader().GetReportAsync("1y", null, 0, nowUtc: Now));
    }

    [Fact]
    public async Task TeachChatAndPromptStudioAreSeparateSourcesAndNotConversionRuns()
    {
        Write("11.jsonl", Started(Now.AddHours(-1)), Call(Now.AddHours(-1), "AgentA", 10, 1));
        Write("usage/teach.jsonl", Call(Now.AddHours(-2), "TeachParser", 30, 3, session: "teach-20260107-100000-abc123"),
            Call(Now.AddHours(-2), "TeachParser", 40, 4, session: "teach-20260107-100000-abc123"));
        Write("usage/chat.jsonl", Call(Now.AddMinutes(-5), "PortalChat", 50, 5));
        Write("usage/prompt-studio.jsonl", Call(Now.AddMinutes(-6), "PromptScorer", 60, 6));

        var all = await Reader().GetReportAsync("all", null, 0, nowUtc: Now);
        var chatOnly = await Reader().GetReportAsync("all", "chat", 0, nowUtc: Now);

        Assert.Equal(
            new[] { ("11", "conversion"), ("chat", "chat"), ("prompt-studio", "prompt-studio"), ("teach:teach-20260107-100000-abc123", "teach") },
            all.ByRun.Select(r => (r.RunId, r.Kind)).OrderBy(r => r.RunId, StringComparer.Ordinal));
        Assert.Equal(2, all.ByRun.Single(r => r.Kind == "teach").Calls);
        Assert.Equal("recorded", all.ByRun.Single(r => r.Kind == "chat").Status);
        Assert.Equal(55, chatOnly.Totals.TotalTokens);
        Assert.Equal(new[] { "PortalChat" }, chatOnly.ByAgent.Select(a => a.Agent));

        // The AI Loop lists top-level metrics files as conversion runs; portal calls from the usage subfolder are
        // separate portal-ai activities, and teach calls belong to their teach session.
        var loopRuns = await new AiLoopReader(NullLogger<AiLoopReader>.Instance, _root).ListRunsAsync();
        Assert.Equal(new[] { "11" }, loopRuns.Where(r => r.ActivityKind != "portal-ai").Select(r => r.RunId));
        Assert.Equal(new[] { "chat", "prompt-studio" }, loopRuns.Where(r => r.ActivityKind == "portal-ai")
            .Select(r => r.ActivityId!.Split(':')[1]).Order(StringComparer.Ordinal));
    }

    [Fact]
    public async Task AnUnfinishedRunIsRunningUntilItGoesQuietAndChangesAreReadAgain()
    {
        var path = Metrics("12.jsonl");
        Write("12.jsonl", Started(Now.AddMinutes(-5)), Call(Now.AddMinutes(-4), "AgentA", 10, 1));
        File.SetLastWriteTimeUtc(path, Now.AddMinutes(-1));
        var reader = Reader();

        var live = await reader.GetReportAsync("24h", null, 0, nowUtc: Now);
        Assert.True(live.AnyRunning);
        Assert.Equal("running", live.ByRun.Single().Status);

        File.AppendAllLines(path, [Call(Now.AddMinutes(-1), "AgentA", 20, 2)]);
        File.SetLastWriteTimeUtc(path, Now.AddMinutes(-45));
        var quiet = await reader.GetReportAsync("24h", null, 0, nowUtc: Now);
        Assert.False(quiet.AnyRunning);
        Assert.Equal("interrupted", quiet.ByRun.Single().Status);
        Assert.Equal(33, quiet.Totals.TotalTokens);
    }

    [Fact]
    public async Task NoMetricsGivesAnEmptyReport()
    {
        Directory.Delete(Path.Combine(_root, "output"), recursive: true);

        var report = await Reader().GetReportAsync("7d", null, 0, nowUtc: Now);

        Assert.Equal(0, report.Totals.Calls);
        Assert.Empty(report.ByRun);
        Assert.Null(report.LastCallAt);
        Assert.All(report.Buckets.Day, b => Assert.Equal(0, b.Calls));
    }

    [Theory]
    [InlineData("118", true)]
    [InlineData("chat", true)]
    [InlineData("teach:teach-20260107-100000-abc123", true)]
    [InlineData("../118", false)]
    [InlineData("teach:../x", false)]
    public void RunIdsAreValidated(string runId, bool valid) => Assert.Equal(valid, TokenUsageReader.IsValidRunId(runId));
}

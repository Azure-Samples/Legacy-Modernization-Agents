using System.Text.Json;
using System.Text.Json.Nodes;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Microsoft.Copilot;
using Microsoft.Extensions.AI;
using Xunit;
using ChatMessage = Microsoft.Extensions.AI.ChatMessage;

namespace CobolToQuarkusMigration.Tests.Agents.Infrastructure;

// Token counts are only worth showing if they are the provider's own. These pin that the Copilot usage
// events are summed per request, that anything not reported stays unknown rather than zero, and that
// calls made outside a conversion run are still recorded.
public sealed class TokenUsageCaptureTests : IDisposable
{
    private readonly string _root = Path.Combine(Directory.GetCurrentDirectory(), ".token-usage-" + Guid.NewGuid().ToString("N"));

    public void Dispose()
    {
        try { Directory.Delete(_root, recursive: true); } catch (IOException) { }
    }

    private static AssistantUsageData Usage(long? input, long? output, long? cacheRead = null, double? nanoAiu = null,
        double? cost = null, AiCreditsStatus? credits = null)
    {
#pragma warning disable MCPSDK001
        return new AssistantUsageData
        {
            Model = "model-a",
            InputTokens = input,
            OutputTokens = output,
            CacheReadTokens = cacheRead,
            Cost = cost,
            CopilotUsage = nanoAiu is { } n ? new AssistantUsageCopilotUsage { Model = "model-a", TotalNanoAiu = n } : null,
            AiCreditsStatus = credits,
        };
#pragma warning restore MCPSDK001
    }

    [Fact]
    public void NoUsageEventMeansUnknownNotZero()
    {
        new CopilotUsageTotals().ToUsageDetails().Should().BeNull();
    }

    [Fact]
    public void UsageEventsOfOneRequestAreSummed()
    {
        var totals = new CopilotUsageTotals();
        totals.Add(Usage(1000, 50, cacheRead: 800, nanoAiu: 1_000_000, cost: 1));
        totals.Add(Usage(1200, 70, cacheRead: 1000, nanoAiu: 2_000_000, cost: 1));

        var usage = totals.ToUsageDetails()!;

        usage.InputTokenCount.Should().Be(2200);
        usage.OutputTokenCount.Should().Be(120);
        usage.TotalTokenCount.Should().Be(2320);
        usage.CachedInputTokenCount.Should().Be(1800);
        usage.ReasoningTokenCount.Should().BeNull();
        var reported = LlmUsage.From(usage);
        reported.NanoAiu.Should().Be(3_000_000);
        reported.Cost.Should().Be(2);
        reported.CacheWriteTokens.Should().BeNull();
    }

    [Fact]
    public void ACountMissingFromAnyEventIsNotReportedAsAPartialSum()
    {
        var totals = new CopilotUsageTotals();
        totals.Add(Usage(1000, 50, cacheRead: 800, nanoAiu: 1_000_000));
        totals.Add(Usage(1200, null, cacheRead: null, nanoAiu: 5, credits: AiCreditsStatus.Unavailable));

        var usage = totals.ToUsageDetails()!;

        usage.InputTokenCount.Should().Be(2200);
        usage.OutputTokenCount.Should().BeNull();
        usage.TotalTokenCount.Should().BeNull();
        usage.CachedInputTokenCount.Should().BeNull();
        LlmUsage.From(usage).NanoAiu.Should().BeNull("unavailable billing is unknown, not free");
    }

    [Fact]
    public async Task ALateUsageEventIsWaitedForBriefly()
    {
        var totals = new CopilotUsageTotals();
        var wait = totals.WaitForFirstAsync(TimeSpan.FromSeconds(10));
        wait.IsCompleted.Should().BeFalse();

        totals.Add(Usage(5, 1));

        await wait.WaitAsync(TimeSpan.FromSeconds(5));
        totals.ToUsageDetails()!.InputTokenCount.Should().Be(5);
    }

    [Fact]
    public void ResponsesApiUsageCarriesCachedAndReasoningCountsOnlyWhenPresent()
    {
        var usage = ResponsesApiClient.ReportedUsage(JsonNode.Parse(
            """{"input_tokens":40,"output_tokens":9,"input_tokens_details":{"cached_tokens":32},"output_tokens_details":{"reasoning_tokens":4}}""")!);
        usage.InputTokenCount.Should().Be(40);
        usage.CachedInputTokenCount.Should().Be(32);
        usage.ReasoningTokenCount.Should().Be(4);
        usage.TotalTokenCount.Should().BeNull("the service did not send a total");

        ResponsesApiClient.ReportedUsage(JsonNode.Parse("""{"input_tokens":40}""")!).OutputTokenCount.Should().BeNull();
    }

    private sealed class FixedClient(Func<ChatResponse> reply) : IChatClient
    {
        public Task<ChatResponse> GetResponseAsync(IEnumerable<ChatMessage> messages, ChatOptions? options = null,
            CancellationToken cancellationToken = default) => Task.FromResult(reply());

        public IAsyncEnumerable<ChatResponseUpdate> GetStreamingResponseAsync(IEnumerable<ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default) => throw new NotSupportedException();

        public object? GetService(Type serviceType, object? serviceKey = null) => null;
        public void Dispose() { }
    }

    private List<JsonElement> Lines(AiUsageLog log, string source) =>
        File.ReadAllLines(log.FilePath(source)).Select(l => JsonDocument.Parse(l).RootElement.Clone()).ToList();

    [Fact]
    public async Task CallsOutsideARunAreRecordedApartFromRunMetrics()
    {
        var log = new AiUsageLog(Path.Combine(_root, "output", ".metrics"));
        var client = new FixedClient(() => new ChatResponse(new ChatMessage(ChatRole.Assistant, "fine"))
        {
            Usage = new UsageDetails { InputTokenCount = 21, OutputTokenCount = 4, CachedInputTokenCount = 16 },
        });

        await log.RecordAsync(AiUsageLog.Chat, null, "PortalChat", "model-a", client,
            [new ChatMessage(ChatRole.User, "hello")], null);
        await log.RecordAsync(AiUsageLog.Chat, null, "PortalChat", "model-a",
            new FixedClient(() => new ChatResponse(new ChatMessage(ChatRole.Assistant, "no usage"))),
            [new ChatMessage(ChatRole.User, "again")], null);
        var failing = () => log.RecordAsync(AiUsageLog.Chat, "s-1", "PortalChat", "model-a",
            new FixedClient(() => throw new InvalidOperationException("private detail: x")), [new ChatMessage(ChatRole.User, "x")], null);
        await failing.Should().ThrowAsync<InvalidOperationException>();

        log.FilePath(AiUsageLog.Chat).Should().Be(Path.Combine(_root, "output", ".metrics", "usage", "chat.jsonl"));
        var all = Lines(log, AiUsageLog.Chat);
        // Each call writes a start line before its outcome so the AI Loop can show it while the model is working.
        all.Select(l => l.GetProperty("event").GetString()).Should().Equal(
            AiLoopEvents.LlmRequestStarted, AiLoopEvents.LlmCall, AiLoopEvents.LlmRequestStarted, AiLoopEvents.LlmCall,
            AiLoopEvents.LlmRequestStarted, AiLoopEvents.LlmCall);
        all[0].GetProperty("requestId").GetString().Should().NotBeNullOrEmpty()
            .And.Be(all[1].GetProperty("requestId").GetString());
        var lines = all.Where(l => l.GetProperty("event").GetString() == AiLoopEvents.LlmCall).ToList();
        lines.Should().HaveCount(3);
        lines[0].GetProperty("event").GetString().Should().Be(AiLoopEvents.LlmCall);
        lines[0].GetProperty("source").GetString().Should().Be("chat");
        lines[0].GetProperty("inputTokens").GetInt64().Should().Be(21);
        lines[0].GetProperty("cacheReadTokens").GetInt64().Should().Be(16);
        lines[0].GetProperty("promptChars").GetInt32().Should().Be(5);
        lines[1].GetProperty("inputTokens").ValueKind.Should().Be(JsonValueKind.Null);
        lines[1].GetProperty("success").GetBoolean().Should().BeTrue();
        lines[2].GetProperty("success").GetBoolean().Should().BeFalse();
        lines[2].GetProperty("session").GetString().Should().Be("s-1");
        lines[2].GetProperty("error").GetString().Should().Be("InvalidOperationException");
        File.ReadAllText(log.FilePath(AiUsageLog.Chat)).Should().NotContain("private detail");
    }

    [Fact]
    public async Task AWrappedClientRecordsTheServiceAndCommandItWasGiven()
    {
        var log = new AiUsageLog(Path.Combine(_root, "output", ".metrics"));
        var reply = new FixedClient(() => new ChatResponse(new ChatMessage(ChatRole.Assistant, "ok")));

        await log.Wrap(AiUsageLog.Teach, "t1", "ParserTeachAgent", "model-a", reply, "GitHub Copilot", AiUsageLog.TeachEndpoint)
            .GetResponseAsync([new ChatMessage(ChatRole.User, "x")]);
        await log.Wrap(AiUsageLog.Teach, "t2", "ParserTeachAgent", "model-a", reply)
            .GetResponseAsync([new ChatMessage(ChatRole.User, "x")]);

        var lines = Lines(log, AiUsageLog.Teach);
        lines.Should().HaveCount(4);
        lines.Take(2).Select(l => (l.GetProperty("provider").GetString(), l.GetProperty("endpoint").GetString()))
            .Should().AllBeEquivalentTo(("GitHub Copilot", "teach-parser run"));
        lines[3].GetProperty("provider").GetString().Should().Be("unknown", "without an override the client is asked");
        lines[3].GetProperty("endpoint").ValueKind.Should().Be(JsonValueKind.Null);
    }

    [Theory]
    [InlineData("AzureOpenAI", "Azure OpenAI")]
    [InlineData(" githubcopilotsdk ", "GitHub Copilot")]
    [InlineData("GitHubCopilot", "GitHub Copilot")]
    [InlineData("openai", "OpenAI")]
    [InlineData("SomethingNew", "SomethingNew")]
    public void ServiceTypesGetTheNamesConversionRunsUse(string serviceType, string name) =>
        AiUsageLog.ServiceName(serviceType).Should().Be(name);

    [Fact]
    public void AnInvalidSourceCannotEscapeTheUsageFolder()
    {
        var log = new AiUsageLog(Path.Combine(_root, "m"));
        var act = () => log.Record("../run", null, "A", "p", "m", 1, true, 1, 1, null);
        act.Should().Throw<ArgumentException>();
        Directory.Exists(Path.Combine(_root, "m")).Should().BeFalse();
    }
}

using Microsoft.Copilot;
using Microsoft.Extensions.AI;
using CobolToQuarkusMigration.Helpers;

namespace CobolToQuarkusMigration.Agents.Infrastructure;

// Sums the SDK's assistant.usage events for one request; a session can make several model calls.
// A count is reported only when every usage event carried it, so a partial sum never poses as a total.
internal sealed class CopilotUsageTotals
{
    private readonly object _lock = new();
    private readonly TaskCompletionSource _first = new(TaskCreationOptions.RunContinuationsAsynchronously);
    private int _events;
    private Sum _input, _output, _cacheRead, _cacheWrite, _reasoning, _nanoAiu;
    private SumD _cost;

    public bool Any { get { lock (_lock) return _events > 0; } }

    public void Add(AssistantUsageData data)
    {
        // Missing billing is unavailable, not a zero charge.
        double? nanoAiu = data.CopilotUsage is { } billed && data.AiCreditsStatus != AiCreditsStatus.Unavailable
            ? billed.TotalNanoAiu : null;
#pragma warning disable MCPSDK001
        var cost = data.Cost;
#pragma warning restore MCPSDK001
        lock (_lock)
        {
            _events++;
            _input.Add(data.InputTokens);
            _output.Add(data.OutputTokens);
            _cacheRead.Add(data.CacheReadTokens);
            _cacheWrite.Add(data.CacheWriteTokens);
            _reasoning.Add(data.ReasoningTokens);
            _nanoAiu.Add(nanoAiu is { } n ? (long)Math.Round(n) : null);
            _cost.Add(cost);
        }
        _first.TrySetResult();
    }

    // Lets a caller that saw the session go idle give a usage event dispatched just after it a moment to arrive.
    public async Task WaitForFirstAsync(TimeSpan grace)
    {
        if (Any) return;
        await Task.WhenAny(_first.Task, Task.Delay(grace));
    }

    public UsageDetails? ToUsageDetails()
    {
        lock (_lock)
        {
            if (_events == 0) return null;
            var input = _input.Value(_events);
            var output = _output.Value(_events);
            var usage = new UsageDetails
            {
                InputTokenCount = input,
                OutputTokenCount = output,
                TotalTokenCount = input + output,
                CachedInputTokenCount = _cacheRead.Value(_events),
                ReasoningTokenCount = _reasoning.Value(_events),
            };
            var extra = new AdditionalPropertiesDictionary<long>();
            if (_cacheWrite.Value(_events) is { } cacheWrite) extra[LlmUsage.CacheWriteTokensKey] = cacheWrite;
            if (_nanoAiu.Value(_events) is { } nano) extra[LlmUsage.CopilotNanoAiuKey] = nano;
            if (_cost.Value(_events) is { } cost) extra[LlmUsage.CopilotCostMicrosKey] = (long)Math.Round(cost * 1_000_000);
            if (extra.Count > 0) usage.AdditionalCounts = extra;
            return usage;
        }
    }

    private struct Sum
    {
        private long _total;
        private int _reported;
        public void Add(long? value) { if (value is { } v) { _total += v; _reported++; } }
        public readonly long? Value(int events) => _reported == events ? _total : null;
    }

    private struct SumD
    {
        private double _total;
        private int _reported;
        public void Add(double? value) { if (value is { } v) { _total += v; _reported++; } }
        public readonly double? Value(int events) => _reported == events ? _total : null;
    }
}

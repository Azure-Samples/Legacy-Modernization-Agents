using System.Globalization;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using CobolToQuarkusMigration.Helpers;

namespace McpChatWeb.Services;

public sealed record PortalAiCall(string? RequestId, string? Agent, string? Endpoint, string? Model, string? Provider,
    DateTime? StartedAt, DateTime? FinishedAt, long? DurationMs, string Status, long? InputTokens, long? OutputTokens,
    string? Error);
public sealed record PortalAiSession(string Source, string Label, string Group, IReadOnlyList<string> Endpoints,
    IReadOnlyList<PortalAiCall> Calls, int TotalCalls, long? InputTokens, long? OutputTokens, int CallsWithTokens,
    string RecordPath);

// Model calls the portal makes for its own endpoints (chat, Prompt Studio), read from the usage log
// (Helpers/AiUsageLog: output/.metrics/usage/<source>.jsonl). Metadata only: the log never holds prompts or answers.
// One activity per source and session, or per source and UTC day when the call has no session.
public sealed partial class AiLoopReader
{
    private const string PortalRunPrefix = "portal-";
    private const int MaxPortalCalls = 200;
    private const long MaxPortalFileBytes = 64L * 1024 * 1024;

    // Teach-parser calls are shown with their teach session, not here.
    private static readonly (string Source, string Label)[] PortalSources =
        [(AiUsageLog.Chat, "Portal chat"), (AiUsageLog.PromptStudio, "Prompt Studio")];

    private readonly SemaphoreSlim _portalLock = new(1, 1);
    private readonly Dictionary<string, (long Length, DateTime Write, List<MetricEvent> Events)> _portalCache = [];

    private async Task<IReadOnlyList<AiLoopRunDetail>> PortalAiActivitiesAsync(AiLoopOptions options, CancellationToken ct)
    {
        var folder = Path.Join(RepoRoot, MetricsFolder, AiUsageLog.Folder);
        if (!Directory.Exists(folder) || (File.GetAttributes(folder) & FileAttributes.ReparsePoint) != 0) return [];
        var result = new List<AiLoopRunDetail>();
        foreach (var (source, label) in PortalSources)
        {
            var events = await PortalEventsAsync(Path.Join(folder, source + ".jsonl"), ct);
            foreach (var group in events.Where(e => e.Event is AiLoopEvents.LlmRequestStarted or AiLoopEvents.LlmCall
                             && e.Ts != DateTime.MinValue)
                         .GroupBy(e => e.Str("session") is { } session && IsValidRunId(session)
                             ? "session:" + session : "day:" + e.Ts.ToString("yyyy-MM-dd", CultureInfo.InvariantCulture)))
                result.Add(PortalActivity(source, label, group.Key, group.OrderBy(e => e.Ts).ToList(), options));
        }
        return result;
    }

    private async Task<List<MetricEvent>> PortalEventsAsync(string path, CancellationToken ct)
    {
        await _portalLock.WaitAsync(ct);
        try
        {
            var info = new FileInfo(path);
            if (!info.Exists || (info.Attributes & FileAttributes.ReparsePoint) != 0 || info.Length > MaxPortalFileBytes)
            {
                _portalCache.Remove(path);
                return [];
            }
            if (_portalCache.TryGetValue(path, out var cached) && cached.Length == info.Length && cached.Write == info.LastWriteTimeUtc)
                return cached.Events;
            var events = (await ReadEventsAsync(path, ct)).Events;
            _portalCache[path] = (info.Length, info.LastWriteTimeUtc, events);
            return events;
        }
        finally
        {
            _portalLock.Release();
        }
    }

    private AiLoopRunDetail PortalActivity(string source, string label, string group, List<MetricEvent> events,
        AiLoopOptions options)
    {
        var stale = TimeSpan.FromMinutes(Math.Max(1, options.StaleRunMinutes));
        var now = DateTime.UtcNow;
        var outcomes = events.Where(e => e.Event == AiLoopEvents.LlmCall).ToList();
        var finishedIds = outcomes.Select(e => e.Str("requestId")).OfType<string>().ToHashSet(StringComparer.Ordinal);
        var starts = events.Where(e => e.Event == AiLoopEvents.LlmRequestStarted && e.Str("requestId") is not null).ToList();
        var startsById = starts.GroupBy(e => e.Str("requestId")!, StringComparer.Ordinal)
            .ToDictionary(g => g.Key, g => g.First(), StringComparer.Ordinal);
        var open = starts.Where(e => !finishedIds.Contains(e.Str("requestId")!)).ToList();
        var inFlight = open.Where(e => now - e.Ts <= stale).ToList();

        var calls = new List<PortalAiCall>();
        foreach (var call in outcomes)
        {
            var started = call.Str("requestId") is { } id && startsById.TryGetValue(id, out var s) ? s : null;
            var duration = call.Long("durationMs") is { } ms and >= 0 ? ms : (long?)null;
            calls.Add(new(call.Str("requestId"), call.Str("agent"), call.Str("endpoint") ?? started?.Str("endpoint"),
                call.Str("model"), call.Str("provider"),
                started?.Ts ?? (duration is { } d ? call.Ts.AddMilliseconds(-d) : null), call.Ts, duration,
                Outcome(call) switch { "succeeded" => "completed", { } other => other, null => "unknown" },
                call.Long("inputTokens"), call.Long("outputTokens"), call.Str("error")));
        }
        foreach (var start in open)
            calls.Add(new(start.Str("requestId"), start.Str("agent"), start.Str("endpoint"), start.Str("model"),
                start.Str("provider"), start.Ts, null, null, now - start.Ts <= stale ? "running" : "unknown",
                null, null, null));
        calls = calls.OrderBy(c => c.StartedAt ?? c.FinishedAt).ToList();

        var last = events.Last();
        var lastOutcome = outcomes.LastOrDefault();
        var status = inFlight.Count > 0 ? "running"
            : open.Count > 0 && (lastOutcome is null || open.Max(e => e.Ts) > lastOutcome.Ts) ? "interrupted"
            : lastOutcome is null ? "unknown" : Outcome(lastOutcome) switch { "succeeded" => "completed", "failed" => "failed", "cancelled" => "cancelled", _ => "unknown" };
        var withTokens = outcomes.Where(c => c.Long("inputTokens") is not null && c.Long("outputTokens") is not null).ToList();
        var endpoints = events.Select(e => e.Str("endpoint")).OfType<string>().Distinct(StringComparer.Ordinal).Order().ToList();
        var current = inFlight.LastOrDefault();
        var stage = current is not null
            ? $"Waiting for the model: {current.Str("agent") ?? "unknown agent"} ({current.Str("endpoint") ?? label})"
            : $"{outcomes.Count} call(s) · last: {lastOutcome?.Str("agent") ?? last.Str("agent") ?? "unknown"}";
        var key = group[(group.IndexOf(':') + 1)..];
        var locator = PortalRunPrefix + Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(source + "\n" + group)))[..24]
            .ToLowerInvariant();
        var busyMs = outcomes.Select(c => c.Long("durationMs")).OfType<long>().Where(d => d >= 0).Sum();
        var summary = new AiLoopRunSummary(locator, "portal-ai", null, status, events[0].Ts,
            status == "running" ? null : lastOutcome?.Ts, status == "running" ? null : busyMs,
            outcomes.Count, outcomes.Count(c => Outcome(c) == "failed"), 0, 0, stage,
            RequestCoverage: starts.Count > 0 ? "portal-endpoint" : "legacy-outcomes-only",
            StartedRequests: starts.Count > 0 ? starts.Count : null,
            CancelledCalls: outcomes.Count(c => Outcome(c) == "cancelled"),
            UnknownCalls: outcomes.Count(c => Outcome(c) == "unknown"),
            OutstandingRequests: starts.Count > 0 ? open.Count : null,
            LastEventAt: last.Ts, ActivityKind: "portal-ai", ActivityId: $"portal:{source}:{key}");
        var requests = open.Select(e => new AiLoopRequest(e.Str("requestId")!, e.Str("agent"), e.Str("endpoint") ?? label,
            e.Str("model"), e.Ts, now - e.Ts <= stale ? "in-flight" : "unknown")).ToList();
        var timeline = events.TakeLast(Math.Max(0, options.MaxTimelineEvents))
            .Select(e => new AiLoopEvent(e.Ts, e.Event!, e.Str("agent"), e.Str("endpoint") ?? label,
                e.Event == AiLoopEvents.LlmCall ? Outcome(e) + (e.Str("error") is { } error ? ": " + error : "") : e.Str("model"),
                e.Str("requestId"), Outcome(e)))
            .ToList();
        var recordPath = $"{MetricsFolder}/{AiUsageLog.Folder}/{source}.jsonl";
        var portal = new PortalAiSession(source, label, key, endpoints, calls.TakeLast(MaxPortalCalls).ToList(), calls.Count,
            withTokens.Count == 0 ? null : withTokens.Sum(c => c.Long("inputTokens") ?? 0),
            withTokens.Count == 0 ? null : withTokens.Sum(c => c.Long("outputTokens") ?? 0), withTokens.Count, recordPath);
        var warning = open.Count > inFlight.Count
            ? "Some requests have a recorded start and no outcome for longer than the stale limit. The portal or MCP process may have stopped; their result is unknown."
            : null;
        return new AiLoopRunDetail(summary, null, [], AgentStats(events, requestStartsRecorded: starts.Count > 0), [], timeline,
            warning, requests, [], Logs: [new(recordPath, "Portal model-call usage log (metadata only)", null, true)],
            Portal: portal);
    }

    private AiLoopParserEvidence? ParserEvidenceOf(MetricEvent? started)
    {
        if (started is null || !started.Root.TryGetProperty("parserEvidence", out var evidence)
            || evidence.ValueKind != JsonValueKind.Object
            || !evidence.TryGetProperty("engine", out var engineValue) || engineValue.ValueKind != JsonValueKind.String)
            return null;
        DateTime? written = evidence.TryGetProperty("writtenAt", out var at) && at.ValueKind == JsonValueKind.String
            && DateTimeOffset.TryParse(at.GetString(), CultureInfo.InvariantCulture,
                DateTimeStyles.AssumeUniversal | DateTimeStyles.AdjustToUniversal, out var time) ? time.UtcDateTime : null;
        // The marker is written inside the parse, so the parse whose recorded interval holds it wrote this evidence.
        var parse = written is { } w
            ? NativeActivities().Select(d => d.Summary)
                .Where(s => s.Mode is "rekt-parse" or "rekt-full" && s.StartedAt <= w
                    && w <= (s.FinishedAt ?? s.LastEventAt ?? w).AddMinutes(1))
                .OrderByDescending(s => s.StartedAt).FirstOrDefault()
            : null;
        return new(engineValue.GetString()!, written, parse?.ActivityId, parse?.RunId);
    }
}

using System.Globalization;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Helpers;

namespace McpChatWeb.Services;

public sealed record TokenUsageTotals(int Calls, int CallsWithTokens, long InputTokens, long OutputTokens, long TotalTokens,
    long? CacheReadTokens, long? CacheWriteTokens, long? ReasoningTokens, double? Cost, int CostCalls, double? AiCredits,
    int AiCreditsCalls, int RejectedCalls = 0);

// Calls without reported tokens keep their text sizes in characters; they are never converted into tokens.
// CallsWithoutTokens = FromOlderVersions + FailedBeforeAnswer + NoCountReported: calls whose usage is unknown.
// FromOlderVersions: recorded before usage capture existed (the line has no cacheReadTokens field at all).
// FailedBeforeAnswer: failed with no answer text, so there was nothing to count.
// RejectedBeforeModel: the provider refused the prompt (too large) before the model ran, so no tokens were used;
// these are not in CallsWithoutTokens. NotSent: prompts stopped before sending; they are not calls at all.
// The character sums cover CallsWithoutTokens only.
public sealed record TokenUsageCoverage(int CallsWithoutTokens, int FromOlderVersions, int FailedBeforeAnswer,
    int NoCountReported, int RejectedBeforeModel, int NotSent, long PromptCharsWithoutTokens,
    long ResponseCharsWithoutTokens);

public sealed record TokenUsageRun(string RunId, string Kind, string Status, DateTime? StartedAt, DateTime? FinishedAt,
    DateTime? LastCallAt, string? TargetLanguage, IReadOnlyList<string> Models, int Calls, int CallsWithTokens,
    int CallsWithoutTokens, long InputTokens, long OutputTokens, long TotalTokens, long? CacheReadTokens, double? Cost,
    double? AiCredits, IReadOnlyList<string> Providers, int RejectedCalls = 0);

public sealed record TokenUsageAgent(string Agent, int Calls, int CallsWithTokens, long InputTokens, long OutputTokens,
    long TotalTokens, double? Mean, long? P50, long? P95, long? Max, IReadOnlyList<string> Models,
    IReadOnlyList<string> Providers, int CallsWithoutTokens = 0, int RejectedCalls = 0);

// Work area: "parser" (teach-parser), "code" (conversion runs), "portal" (portal chat and Prompt Studio),
// "other" for any other usage source.
public sealed record TokenUsageArea(string Area, int Calls, int CallsWithTokens, long TotalTokens);

public sealed record TokenUsageBucket(DateTime Start, int Calls, int CallsWithTokens, int CallsWithoutTokens,
    long InputTokens, long OutputTokens, long? CacheReadTokens, int RejectedCalls = 0);

public sealed record TokenUsageBuckets(IReadOnlyList<TokenUsageBucket> Hour, IReadOnlyList<TokenUsageBucket> Day,
    IReadOnlyList<TokenUsageBucket> Week);

public sealed record TokenUsageReport(DateTime GeneratedAt, string Window, DateTime? WindowStart, int TzOffsetMinutes,
    string? RunId, TokenUsageTotals Totals, TokenUsageCoverage Coverage, IReadOnlyList<TokenUsageRun> ByRun,
    IReadOnlyList<TokenUsageAgent> ByAgent, TokenUsageBuckets Buckets, DateTime? FirstCallAt, DateTime? LastCallAt,
    bool AnyRunning, IReadOnlyList<TokenUsageArea> ByArea);

// Token usage as the providers reported it, read from output/.metrics (conversion runs) and output/.metrics/usage
// (teach-parser, portal chat, Prompt Studio). Read-only; a call without reported tokens is counted, never estimated.
public sealed partial class TokenUsageReader
{
    public const string Conversion = "conversion";
    public const int HourBuckets = 48;
    public const int DayBuckets = 30;
    public const int WeekBuckets = 12;
    private const long MaxFileBytes = 256L * 1024 * 1024;

    public static readonly IReadOnlyDictionary<string, TimeSpan?> Windows = new Dictionary<string, TimeSpan?>
    {
        ["24h"] = TimeSpan.FromHours(24),
        ["7d"] = TimeSpan.FromDays(7),
        ["30d"] = TimeSpan.FromDays(30),
        ["90d"] = TimeSpan.FromDays(90),
        ["all"] = null,
    };

    private readonly ILogger<TokenUsageReader> _logger;
    private readonly object _cacheLock = new();
    private readonly Dictionary<string, (long Length, DateTime Write, ParsedFile File)> _cache = new(StringComparer.Ordinal);

    public TokenUsageReader(ILogger<TokenUsageReader> logger, string? repoRoot = null)
    {
        _logger = logger;
        RepoRoot = repoRoot ?? RepositoryRoot.Resolve();
    }

    public string RepoRoot { get; }

    // Matches AiLoopReader's stale guess so both tabs agree on which runs are still going.
    public int StaleRunMinutes { get; set; } = 30;

    [GeneratedRegex("^[A-Za-z0-9_-]{1,64}$")]
    private static partial Regex FileIdPattern();

    [GeneratedRegex("^[a-z][a-z0-9-]{0,31}(:[A-Za-z0-9_-]{1,64})?$|^[A-Za-z0-9_-]{1,64}$")]
    private static partial Regex RunKeyPattern();

    public static bool IsValidRunId(string? runId) => runId is not null && RunKeyPattern().IsMatch(runId);

    private static string? NormalizeFilterRunId(string? runId)
    {
        if (runId is null || !runId.StartsWith("teach:", StringComparison.Ordinal))
            return runId;
        var session = runId["teach:".Length..];
        return session.Length == 0 ? "teach" : AiLoopReader.CanonicalTeachRunId(session);
    }

    private static string ResolveSourceRunId(string source, string? session)
    {
        if (session is null || !FileIdPattern().IsMatch(session))
            return source;
        return source == AiUsageLog.Teach
            ? AiLoopReader.CanonicalTeachRunId(session)
            : $"{source}:{session}";
    }

    private sealed record Call(DateTime Ts, string RunId, string Kind, string Agent, string? Model, string? Provider,
        bool Success, long? Input, long? Output, long? CacheRead, long? CacheWrite, long? Reasoning, double? Cost,
        long? NanoAiu, long PromptChars, long ResponseChars, bool OlderVersion, bool RejectedOutcome = false)
    {
        public bool HasTokens => Input is not null && Output is not null;
        public bool Rejected => RejectedOutcome && !HasTokens;
        public bool Unknown => !HasTokens && !Rejected;
        public long Total => (Input ?? 0) + (Output ?? 0);
    }

    private sealed record RunMeta(string RunId, string Kind, DateTime? StartedAt, DateTime? LastStartedAt,
        DateTime? FinishedAt, string? FinishedStatus, string? TargetLanguage);

    private sealed record Skipped(DateTime Ts, string RunId);

    private sealed record ParsedFile(List<Call> Calls, List<RunMeta> Runs, DateTime LastWriteUtc, List<Skipped> Skips);

    public async Task<TokenUsageReport> GetReportAsync(string window, string? runId, int tzOffsetMinutes,
        CancellationToken ct = default, DateTime? nowUtc = null)
    {
        var now = nowUtc ?? DateTime.UtcNow;
        var span = Windows.TryGetValue(window, out var w) ? w : throw new ArgumentException($"Unknown window '{window}'.");
        var offset = TimeSpan.FromMinutes(Math.Clamp(tzOffsetMinutes, -14 * 60, 14 * 60));
        DateTime? windowStart = span is { } length ? now - length : null;

        var normalizedRunId = NormalizeFilterRunId(runId);
        var files = ReadAll();
        var ended = await AiLoopReader.EndedRunStatusesAsync(RepoRoot, _logger, ct);
        var runs = files.SelectMany(f => f.Runs.Select(r => (Meta: r, Status: Status(r, f.LastWriteUtc, ended, now))))
            .ToList();
        var allCalls = files.SelectMany(f => f.Calls).Where(c => normalizedRunId is null || c.RunId == normalizedRunId).ToList();
        var calls = allCalls.Where(c => windowStart is null || c.Ts >= windowStart).ToList();

        var byRun = runs
            .Select(r => (r.Meta, r.Status, Calls: calls.Where(c => c.RunId == r.Meta.RunId).ToList()))
            .Where(r => r.Calls.Count > 0)
            .Select(r =>
            {
                var t = Totals(r.Calls);
                return new TokenUsageRun(r.Meta.RunId, r.Meta.Kind, r.Status, r.Meta.StartedAt ?? r.Calls.Min(c => c.Ts),
                    r.Meta.FinishedAt, r.Calls.Max(c => c.Ts), r.Meta.TargetLanguage, Models(r.Calls), t.Calls,
                    t.CallsWithTokens, Unknown(t), t.InputTokens, t.OutputTokens, t.TotalTokens,
                    t.CacheReadTokens, t.Cost, t.AiCredits, Providers(r.Calls), t.RejectedCalls);
            })
            .OrderByDescending(r => r.LastCallAt).ThenByDescending(r => r.RunId, StringComparer.Ordinal)
            .ToList();

        var byAgent = calls.GroupBy(c => c.Agent, StringComparer.Ordinal)
            .Select(g =>
            {
                var reported = g.Where(c => c.HasTokens).Select(c => c.Total).Order().ToList();
                var t = Totals(g.ToList());
                return new TokenUsageAgent(g.Key, t.Calls, t.CallsWithTokens, t.InputTokens, t.OutputTokens, t.TotalTokens,
                    reported.Count > 0 ? reported.Average() : null, Percentile(reported, 0.50), Percentile(reported, 0.95),
                    reported.Count > 0 ? reported[^1] : null, Models(g.ToList()), Providers(g.ToList()), Unknown(t),
                    t.RejectedCalls);
            })
            .OrderByDescending(a => a.TotalTokens).ThenByDescending(a => a.Calls).ThenBy(a => a.Agent, StringComparer.Ordinal)
            .ToList();

        var without = calls.Where(c => c.Unknown).ToList();
        var older = without.Count(c => c.OlderVersion);
        var failed = without.Count(c => !c.OlderVersion && !c.Success && c.ResponseChars == 0);
        var notSent = files.SelectMany(f => f.Skips)
            .Count(s => (runId is null || s.RunId == runId) && (windowStart is null || s.Ts >= windowStart));
        return new TokenUsageReport(now, window, windowStart, (int)offset.TotalMinutes, runId, Totals(calls),
            new TokenUsageCoverage(without.Count, older, failed, without.Count - older - failed,
                calls.Count(c => c.Rejected), notSent,
                without.Sum(c => c.PromptChars),
                without.Sum(c => c.ResponseChars)),
            byRun, byAgent,
            new TokenUsageBuckets(
                Buckets(allCalls, now, offset, HourBuckets, local => new DateTime(local.Year, local.Month, local.Day, local.Hour, 0, 0), TimeSpan.FromHours(1)),
                Buckets(allCalls, now, offset, DayBuckets, local => local.Date, TimeSpan.FromDays(1)),
                Buckets(allCalls, now, offset, WeekBuckets, WeekStart, TimeSpan.FromDays(7))),
            allCalls.Count > 0 ? allCalls.Min(c => c.Ts) : null,
            allCalls.Count > 0 ? allCalls.Max(c => c.Ts) : null,
            runs.Any(r => r.Status == "running"),
            Areas(calls));
    }

    internal static string AreaOf(string kind) => kind switch
    {
        Conversion => "code",
        AiUsageLog.Teach => "parser",
        AiUsageLog.Chat or AiUsageLog.PromptStudio => "portal",
        _ => "other",
    };

    // Parser, code and portal are always listed so the split reads the same every time; "other" only when used.
    private static IReadOnlyList<TokenUsageArea> Areas(List<Call> calls)
    {
        var groups = calls.GroupBy(c => AreaOf(c.Kind)).ToDictionary(g => g.Key, g => g.ToList());
        return new[] { "parser", "code", "portal", "other" }
            .Where(area => area != "other" || groups.ContainsKey(area))
            .Select(area =>
            {
                var t = Totals(groups.GetValueOrDefault(area) ?? []);
                return new TokenUsageArea(area, t.Calls, t.CallsWithTokens, t.TotalTokens);
            }).ToList();
    }

    // Weeks start on Monday.
    internal static DateTime WeekStart(DateTime local) => local.Date.AddDays(-(((int)local.DayOfWeek + 6) % 7));

    // Nearest-rank percentile over calls that reported tokens.
    internal static long? Percentile(IReadOnlyList<long> sorted, double q) =>
        sorted.Count == 0 ? null : sorted[Math.Clamp((int)Math.Ceiling(q * sorted.Count) - 1, 0, sorted.Count - 1)];

    private static IReadOnlyList<TokenUsageBucket> Buckets(List<Call> calls, DateTime now, TimeSpan offset, int count,
        Func<DateTime, DateTime> floor, TimeSpan step)
    {
        // Bucket edges are computed on the person's clock (UTC + offset) and reported back as UTC instants.
        var last = floor(DateTime.SpecifyKind(now + offset, DateTimeKind.Unspecified));
        var first = last - step * (count - 1);
        var sums = new Dictionary<DateTime, List<Call>>();
        foreach (var call in calls)
        {
            var key = floor(DateTime.SpecifyKind(call.Ts + offset, DateTimeKind.Unspecified));
            if (key < first || key > last) continue;
            if (!sums.TryGetValue(key, out var list)) sums[key] = list = [];
            list.Add(call);
        }
        return Enumerable.Range(0, count).Select(i =>
        {
            var start = first + step * i;
            var t = Totals(sums.GetValueOrDefault(start) ?? []);
            return new TokenUsageBucket(DateTime.SpecifyKind(start - offset, DateTimeKind.Utc), t.Calls, t.CallsWithTokens,
                Unknown(t), t.InputTokens, t.OutputTokens, t.CacheReadTokens, t.RejectedCalls);
        }).ToList();
    }

    private static TokenUsageTotals Totals(IReadOnlyCollection<Call> calls)
    {
        var reported = calls.Where(c => c.HasTokens).ToList();
        var costed = calls.Where(c => c.Cost is not null).ToList();
        var credited = calls.Where(c => c.NanoAiu is not null).ToList();
        var input = reported.Sum(c => c.Input ?? 0);
        var output = reported.Sum(c => c.Output ?? 0);
        return new TokenUsageTotals(calls.Count, reported.Count, input, output, input + output,
            SumReported(reported, c => c.CacheRead), SumReported(reported, c => c.CacheWrite), SumReported(reported, c => c.Reasoning),
            costed.Count > 0 ? costed.Sum(c => c.Cost!.Value) : null, costed.Count,
            credited.Count > 0 ? credited.Sum(c => c.NanoAiu!.Value) / 1_000_000_000d : null, credited.Count,
            calls.Count(c => c.Rejected));
    }

    // Calls whose usage is unknown; a rejected call is known to have used no tokens.
    private static int Unknown(TokenUsageTotals t) => t.Calls - t.CallsWithTokens - t.RejectedCalls;

    // Null when no call reported the count, so "not reported" never shows up as zero.
    private static long? SumReported(List<Call> calls, Func<Call, long?> field) =>
        calls.Any(c => field(c) is not null) ? calls.Sum(c => field(c) ?? 0) : null;

    private static IReadOnlyList<string> Models(IEnumerable<Call> calls) =>
        calls.Where(c => !string.IsNullOrWhiteSpace(c.Model)).GroupBy(c => c.Model!, StringComparer.Ordinal)
            .OrderByDescending(g => g.Count()).ThenBy(g => g.Key, StringComparer.Ordinal).Select(g => g.Key).ToList();

    // Calls recorded before the provider was written have none; they add nothing here.
    private static IReadOnlyList<string> Providers(IEnumerable<Call> calls) =>
        calls.Where(c => !string.IsNullOrWhiteSpace(c.Provider)).GroupBy(c => c.Provider!, StringComparer.Ordinal)
            .OrderByDescending(g => g.Count()).ThenBy(g => g.Key, StringComparer.Ordinal).Select(g => g.Key).ToList();

    private string Status(RunMeta run, DateTime lastWriteUtc, Dictionary<string, (string Status, DateTime? FinishedAt)> ended,
        DateTime now)
    {
        if (run.Kind != Conversion) return "recorded";
        if (run.FinishedStatus is { } finished) return finished;
        if (ended.TryGetValue(run.RunId, out var db) && db.FinishedAt >= run.LastStartedAt) return db.Status;
        if (run.LastStartedAt is null) return "unknown";
        return now - lastWriteUtc > TimeSpan.FromMinutes(Math.Max(1, StaleRunMinutes)) ? "interrupted" : "running";
    }

    // ── files ───────────────────────────────────────────────────────────────

    private List<ParsedFile> ReadAll()
    {
        var root = Path.Join(RepoRoot, AiLoopReader.MetricsFolder);
        var candidates = new List<(FileInfo File, string? Source)>();
        if (Directory.Exists(root))
        {
            candidates.AddRange(new DirectoryInfo(root).EnumerateFiles("*.jsonl").Select(f => (f, (string?)null)));
            var usage = Path.Join(root, AiUsageLog.Folder);
            if (Directory.Exists(usage))
                candidates.AddRange(new DirectoryInfo(usage).EnumerateFiles("*.jsonl")
                    .Select(f => (f, (string?)Path.GetFileNameWithoutExtension(f.Name))));
        }

        lock (_cacheLock)
        {
            var result = new List<ParsedFile>();
            var seen = new HashSet<string>(StringComparer.Ordinal);
            foreach (var (file, source) in candidates)
            {
                var id = Path.GetFileNameWithoutExtension(file.Name);
                if (!FileIdPattern().IsMatch(id) || (source is not null && !IsValidRunId(source))) continue;
                if ((file.Attributes & FileAttributes.ReparsePoint) != 0 || file.Length > MaxFileBytes) continue;
                seen.Add(file.FullName);
                if (_cache.TryGetValue(file.FullName, out var cached) && cached.Length == file.Length
                    && cached.Write == file.LastWriteTimeUtc)
                {
                    result.Add(cached.File);
                    continue;
                }
                var parsed = Parse(file, id, source);
                _cache[file.FullName] = (file.Length, file.LastWriteTimeUtc, parsed);
                result.Add(parsed);
            }
            foreach (var stale in _cache.Keys.Where(k => !seen.Contains(k)).ToList()) _cache.Remove(stale);
            return result;
        }
    }

    private ParsedFile Parse(FileInfo file, string fileId, string? source)
    {
        var calls = new List<Call>();
        var skips = new List<Skipped>();
        DateTime? firstStarted = null, lastStarted = null, finishedAt = null, firstTs = null;
        string? finishedStatus = null, targetLanguage = null;
        var sessions = new Dictionary<string, DateTime>(StringComparer.Ordinal);
        try
        {
            using var stream = new FileStream(file.FullName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite | FileShare.Delete);
            using var reader = new StreamReader(stream);
            string? line;
            while ((line = reader.ReadLine()) is not null)
            {
                if (string.IsNullOrWhiteSpace(line)) continue;
                JsonElement root;
                try
                {
                    using var doc = JsonDocument.Parse(line);
                    root = doc.RootElement.Clone();
                }
                catch (JsonException)
                {
                    continue;
                }
                if (root.ValueKind != JsonValueKind.Object || Time(root) is not { } ts) continue;
                firstTs ??= ts;
                switch (Str(root, "event"))
                {
                    case AiLoopEvents.RunStarted when source is null:
                        firstStarted ??= ts;
                        lastStarted = ts;
                        (finishedAt, finishedStatus) = (null, null);
                        targetLanguage = Str(root, "targetLanguage") ?? targetLanguage;
                        break;
                    case AiLoopEvents.RunFinished when source is null:
                        (finishedAt, finishedStatus) = (ts, Str(root, "status") ?? "unknown");
                        break;
                    case AiLoopEvents.LlmCall:
                        var session = source is null ? null : Str(root, "session");
                        var runId = source is null ? fileId : ResolveSourceRunId(source, session);
                        calls.Add(new Call(ts, runId, source ?? Conversion, Str(root, "agent") ?? "(unknown)",
                            Str(root, "model"), Str(root, "provider"), Bool(root, "success") ?? Str(root, "outcome") == "succeeded",
                            Long(root, "inputTokens"), Long(root, "outputTokens"), Long(root, "cacheReadTokens"),
                            Long(root, "cacheWriteTokens"), Long(root, "reasoningTokens"), Double(root, "cost"),
                            Long(root, "nanoAiu"), Long(root, "promptChars") ?? 0, Long(root, "responseChars") ?? 0,
                            !root.TryGetProperty("cacheReadTokens", out _),
                            Str(root, "outcome") == AiLoopEvents.Rejected));
                        if (source is not null)
                            sessions.TryAdd(runId, ts);
                        break;
                    case AiLoopEvents.LlmCallSkipped:
                        var skippedSession = source is null ? null : Str(root, "session");
                        skips.Add(new Skipped(ts, source is null ? fileId : ResolveSourceRunId(source, skippedSession)));
                        break;
                }
            }
        }
        catch (IOException ex)
        {
            _logger.LogWarning("Could not read metrics {Path}: {Message}", file.FullName, ex.Message);
        }

        var runs = source is null
            ? (firstStarted is not null || calls.Count > 0
                ? [new RunMeta(fileId, Conversion, firstStarted ?? firstTs, lastStarted, finishedAt, finishedStatus, targetLanguage)]
                : new List<RunMeta>())
            : sessions.Select(s => new RunMeta(s.Key, source, s.Value, null, null, null, null)).ToList();
        return new ParsedFile(calls, runs, file.LastWriteTimeUtc, skips);
    }

    private static DateTime? Time(JsonElement root) =>
        Str(root, "ts") is { } text && DateTimeOffset.TryParse(text, CultureInfo.InvariantCulture,
            DateTimeStyles.AssumeUniversal | DateTimeStyles.AdjustToUniversal, out var parsed)
            ? parsed.UtcDateTime : null;

    private static string? Str(JsonElement root, string name) =>
        root.TryGetProperty(name, out var v) && v.ValueKind == JsonValueKind.String ? v.GetString() : null;

    // Negative counts are not a report of anything; treat them as missing.
    private static long? Long(JsonElement root, string name) =>
        root.TryGetProperty(name, out var v) && v.ValueKind == JsonValueKind.Number && v.TryGetInt64(out var n) && n >= 0 ? n : null;

    private static double? Double(JsonElement root, string name) =>
        root.TryGetProperty(name, out var v) && v.ValueKind == JsonValueKind.Number && v.TryGetDouble(out var n)
            && double.IsFinite(n) && n >= 0 ? n : null;

    private static bool? Bool(JsonElement root, string name) =>
        root.TryGetProperty(name, out var v) && v.ValueKind is JsonValueKind.True or JsonValueKind.False ? v.GetBoolean() : null;
}

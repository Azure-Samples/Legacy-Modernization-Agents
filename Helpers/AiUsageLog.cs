using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents.Infrastructure;
using Microsoft.Extensions.AI;

namespace CobolToQuarkusMigration.Helpers;

// Model calls made outside a conversion run (teach-parser, portal chat, Prompt Studio). They live in a
// subfolder because the AI Loop lists every output/.metrics/*.jsonl as a conversion run. RecordAsync also
// writes an llm_request_started line first, so the AI Loop can show a call as running. Metadata only.
public sealed partial class AiUsageLog(string metricsFolder)
{
    public const string Folder = "usage";
    public const string Teach = "teach";
    public const string Chat = "chat";
    public const string PromptStudio = "prompt-studio";

    // The command teach calls are recorded under. The endpoint URL stays in the teach journal only.
    public const string TeachEndpoint = "teach-parser run";

    private static readonly object WriteLock = new();
    private static readonly JsonSerializerOptions Json = new() { PropertyNamingPolicy = JsonNamingPolicy.CamelCase };

    public string FilePath(string source) => Path.Combine(metricsFolder, Folder, source + ".jsonl");

    public static AiUsageLog ForRepository(string? repoRoot = null) =>
        new(Path.Combine(repoRoot ?? RepositoryRootLocator.ConfiguredOrCurrentDirectory(),
            "output", ".metrics"));

    public static string ProviderOf(IChatClient client) =>
        client is CopilotChatClient ? "GitHub Copilot"
            : client.GetService<ChatClientMetadata>()?.ProviderName ?? "unknown";

    // The configured ServiceType as conversion runs write it (AgentBase.ProviderName); other values are kept as given.
    public static string ServiceName(string serviceType) => serviceType.Trim().ToLowerInvariant() switch
    {
        "azureopenai" => "Azure OpenAI",
        "githubcopilot" or "githubcopilotsdk" => "GitHub Copilot",
        "openai" => "OpenAI",
        _ => serviceType.Trim(),
    };

    [GeneratedRegex("^[a-z][a-z0-9-]{0,31}$")]
    private static partial Regex SourcePattern();

    public void Record(string source, string? session, string agent, string provider, string model, long durationMs,
        bool success, int promptChars, int responseChars, UsageDetails? usage, string? error = null, bool cancelled = false,
        string? requestId = null, string? endpoint = null, string? rejectedReason = null)
    {
        if (!SourcePattern().IsMatch(source)) throw new ArgumentException($"Invalid usage source '{source}'.", nameof(source));
        var reported = LlmUsage.From(usage);
        Append(source, JsonSerializer.Serialize(new
        {
            Ts = DateTime.UtcNow.ToString("o"),
            Event = AiLoopEvents.LlmCall,
            Source = source,
            Session = session,
            RequestId = requestId,
            Endpoint = endpoint,
            Outcome = AiLoopEvents.Outcome(success, cancelled, rejectedReason),
            Reason = rejectedReason,
            Agent = agent,
            Provider = provider,
            Model = model,
            DurationMs = durationMs,
            Success = success,
            PromptChars = promptChars,
            ResponseChars = responseChars,
            reported.InputTokens,
            reported.OutputTokens,
            reported.CacheReadTokens,
            reported.CacheWriteTokens,
            reported.ReasoningTokens,
            reported.Cost,
            reported.NanoAiu,
            Error = error?.Split(':', 2)[0],
        }, Json));
    }

    public string RequestStarted(string source, string? session, string agent, string provider, string model, string? endpoint)
    {
        if (!SourcePattern().IsMatch(source)) throw new ArgumentException($"Invalid usage source '{source}'.", nameof(source));
        var requestId = Guid.NewGuid().ToString("N");
        Append(source, JsonSerializer.Serialize(new
        {
            Ts = DateTime.UtcNow.ToString("o"),
            Event = AiLoopEvents.LlmRequestStarted,
            Source = source,
            Session = session,
            RequestId = requestId,
            Endpoint = endpoint,
            Agent = agent,
            Provider = provider,
            Model = model,
        }, Json));
        return requestId;
    }

    private void Append(string source, string line)
    {
        try
        {
            var path = FilePath(source);
            Directory.CreateDirectory(Path.GetDirectoryName(path)!);
            lock (WriteLock) File.AppendAllText(path, line + Environment.NewLine);
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
            // Usage accounting must never break the feature that made the call.
            Console.Error.WriteLine($"[AiUsageLog] Could not record {source} usage: {ex.Message}");
        }
    }

    // endpoint names the portal route (or command) the call was made for; the AI Loop groups and labels by it.
    // provider overrides what the client reports, for callers that know the configured AI service.
    public async Task<ChatResponse> RecordAsync(string source, string? session, string agent, string model, IChatClient client,
        IList<Microsoft.Extensions.AI.ChatMessage> messages, ChatOptions? options, CancellationToken cancellationToken = default,
        string? endpoint = null, string? provider = null)
    {
        var promptChars = messages.Sum(m => m.Text?.Length ?? 0);
        provider = string.IsNullOrWhiteSpace(provider) ? ProviderOf(client) : provider;
        var requestId = RequestStarted(source, session, agent, provider, model, endpoint);
        var stopwatch = System.Diagnostics.Stopwatch.StartNew();
        try
        {
            var response = await client.GetResponseAsync(messages, options, cancellationToken);
            Record(source, session, agent, provider, model, stopwatch.ElapsedMilliseconds, true, promptChars,
                response.Text?.Length ?? 0, response.Usage, requestId: requestId, endpoint: endpoint);
            return response;
        }
        catch (Exception ex)
        {
            Record(source, session, agent, provider, model, stopwatch.ElapsedMilliseconds, false, promptChars, 0,
                null, ex.GetType().Name, ex is OperationCanceledException, requestId, endpoint,
                LlmErrorClassifier.IsPromptTooLarge(ex) ? AiLoopEvents.PromptTooLargeReason : null);
            throw;
        }
    }

    // For callers that hand the client to an agent (teach-parser): every non-streaming call through it is recorded.
    public IChatClient Wrap(string source, string? session, string agent, string model, IChatClient client,
        string? provider = null, string? endpoint = null) =>
        new RecordingChatClient(this, source, session, agent, model, client, provider, endpoint);

    private sealed class RecordingChatClient(AiUsageLog log, string source, string? session, string agent, string model,
        IChatClient inner, string? provider, string? endpoint) : DelegatingChatClient(inner)
    {
        public override Task<ChatResponse> GetResponseAsync(IEnumerable<Microsoft.Extensions.AI.ChatMessage> messages,
            ChatOptions? options = null, CancellationToken cancellationToken = default) =>
            log.RecordAsync(source, session, agent, model, InnerClient, messages as IList<Microsoft.Extensions.AI.ChatMessage> ?? messages.ToList(),
                options, cancellationToken, endpoint, provider);
    }
}

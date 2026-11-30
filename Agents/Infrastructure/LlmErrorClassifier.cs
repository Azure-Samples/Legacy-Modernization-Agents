using System.ClientModel;
using System.Net;
using System.Text.RegularExpressions;

namespace CobolToQuarkusMigration.Agents.Infrastructure;

/// <summary>
/// Decides what a failed model call was and how long to wait before trying again.
/// Every agent's retry loop asks this class, so a 429 is recognised the same way
/// whichever provider or agent produced it.
/// </summary>
public static class LlmErrorClassifier
{
    /// <summary>Cooldown applied when a 429 carries no Retry-After header.</summary>
    public static readonly TimeSpan DefaultRateLimitCooldown = TimeSpan.FromSeconds(15);

    private static readonly Regex RetryAfterInMessage = new(
        @"(?:retry|try again)\s+(?:after|in)\s+(\d+(?:\.\d+)?)\s*(ms|milliseconds?|s|sec|seconds?)\b",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    /// <summary>True when the provider rejected the call for exceeding a rate or quota limit.</summary>
    public static bool IsRateLimit(Exception ex)
    {
        for (var e = ex; e is not null; e = e.InnerException)
        {
            if (e is RateLimitedException) return true;
            if (StatusOf(e) == 429) return true;

            var message = e.Message.ToLowerInvariant();
            if (message.Contains("rate limit") || message.Contains("ratelimit") ||
                StatusCodeInMessage(message, "429") || message.Contains("too many requests") ||
                message.Contains("toomanyrequests") || message.Contains("quota exceeded"))
                return true;
        }
        return false;
    }

    // A status code only as a number of its own: "you requested 142900 tokens" is not a 429.
    private static bool StatusCodeInMessage(string message, string code) =>
        Regex.IsMatch(message, $@"(?<![\d.,]){code}(?![\d.,]\d|\d)");

    /// <summary>True for failures worth retrying soon: timeouts, dropped connections, 5xx.</summary>
    public static bool IsTransient(Exception ex)
    {
        if (IsRateLimit(ex)) return false;

        // Type first. A timeout is transient however its message happens to be worded, and the
        // Copilot client's own timeout says "did not respond within N minutes", in which the
        // substring checks below never find the word "timeout".
        if (ex is TimeoutException or HttpRequestException or TaskCanceledException)
            return true;
        if (StatusOf(ex) is >= 500 and <= 599) return true;

        var message = ex.Message.ToLowerInvariant();
        return message.Contains("timeout") ||
               message.Contains("temporarily unavailable") ||
               message.Contains("service unavailable") ||
               StatusCodeInMessage(message, "502") ||
               StatusCodeInMessage(message, "503") ||
               StatusCodeInMessage(message, "504") ||
               message.Contains("connection") ||
               // The Copilot CLI reports a network that is missing or not yet back as a failure
               // to reach the model catalogue. A laptop waking from sleep produces exactly this,
               // and treating it as permanent drops the program from the run for good.
               message.Contains("failed to list models");
    }

    // Copilot: "exceeds the model's prompt budget"; OpenAI/Azure: "context_length_exceeded", "maximum context
    // length"; Responses API: "exceeds the context window"; Anthropic: "prompt is too long".
    private static readonly Regex PromptTooLargeMessage = new(
        @"prompt budget|context[_ ]length[_ ]exceeded|maximum context length|exceeds the context window|prompt is too long",
        RegexOptions.IgnoreCase | RegexOptions.Compiled);

    // IncludesOutput: OpenAI's "maximum context length" is the whole window, prompt plus the requested output.
    private static readonly (Regex Pattern, int TokensGroup, int LimitGroup, bool IncludesOutput)[] PromptTooLargeCounts =
    [
        (new(@"\((\d+) tokens; limit (\d+)\)", RegexOptions.IgnoreCase | RegexOptions.Compiled), 1, 2, false),
        (new(@"maximum context length is (\d+) tokens.*?resulted in (\d+) tokens", RegexOptions.IgnoreCase | RegexOptions.Singleline | RegexOptions.Compiled), 2, 1, true),
        (new(@"(\d+) tokens > (\d+) maximum", RegexOptions.IgnoreCase | RegexOptions.Compiled), 1, 2, false),
    ];

    // True when the provider refused the prompt as larger than the model accepts; the model did not run.
    public static bool IsPromptTooLarge(Exception ex)
    {
        // "Request too large ... tokens per min" is a rate limit, not a prompt that can never fit.
        if (IsRateLimit(ex)) return false;
        for (var e = ex; e is not null; e = e.InnerException)
            if (e is PromptTooLargeException || PromptTooLargeMessage.IsMatch(e.Message)) return true;
        return false;
    }

    // The prompt size and limit the provider stated in its rejection; null where it did not say.
    public static (int? PromptTokens, int? LimitTokens) PromptTooLargeSize(Exception ex)
    {
        var stated = Stated(ex);
        return (stated?.Tokens, stated?.Limit);
    }

    // The most prompt tokens the provider said it accepts. A whole-window limit has the call's requested
    // output taken off; when that is unknown the limit is not a prompt limit, so null.
    public static int? StatedPromptLimit(Exception ex, int? maxOutputTokens)
    {
        if (Stated(ex) is not { } stated) return null;
        if (!stated.IncludesOutput) return stated.Limit;
        return maxOutputTokens is > 0 && stated.Limit > maxOutputTokens ? stated.Limit - maxOutputTokens : null;
    }

    private static (int Tokens, int Limit, bool IncludesOutput)? Stated(Exception ex)
    {
        for (var e = ex; e is not null; e = e.InnerException)
            foreach (var (pattern, tokensGroup, limitGroup, includesOutput) in PromptTooLargeCounts)
                if (pattern.Match(e.Message) is { Success: true } match
                    && int.TryParse(match.Groups[tokensGroup].Value, System.Globalization.NumberStyles.None,
                        System.Globalization.CultureInfo.InvariantCulture, out var tokens)
                    && int.TryParse(match.Groups[limitGroup].Value, System.Globalization.NumberStyles.None,
                        System.Globalization.CultureInfo.InvariantCulture, out var limit))
                    return (tokens, limit, includesOutput);
        return null;
    }

    /// <summary>True when the provider's content filter blocked the prompt or the answer.</summary>
    public static bool IsContentFilter(Exception ex)
    {
        var message = ex.Message.ToLowerInvariant();
        return message.Contains("content_filter") ||
               message.Contains("content filter") ||
               message.Contains("filtered") ||
               message.Contains("content management policy");
    }

    /// <summary>
    /// The wait the provider asked for, read from the exception's response headers or,
    /// failing that, from its message. Null when the provider did not say.
    /// </summary>
    public static TimeSpan? GetRetryAfter(Exception ex)
    {
        for (var e = ex; e is not null; e = e.InnerException)
        {
            if (e is RateLimitedException { RetryAfter: { } known }) return known;

            var fromHeaders = e switch
            {
                ClientResultException cre => FromHeaders(name =>
                    cre.GetRawResponse() is { } r && r.Headers.TryGetValue(name, out var v) ? v : null),
                Azure.RequestFailedException rfe => FromHeaders(name =>
                    rfe.GetRawResponse() is { } r && r.Headers.TryGetValue(name, out var v) ? v : null),
                _ => null
            };
            if (fromHeaders is not null) return fromHeaders;

            var match = RetryAfterInMessage.Match(e.Message);
            if (match.Success && double.TryParse(match.Groups[1].Value,
                    System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture, out var amount))
            {
                return match.Groups[2].Value.StartsWith("m", StringComparison.OrdinalIgnoreCase)
                    ? TimeSpan.FromMilliseconds(amount)
                    : TimeSpan.FromSeconds(amount);
            }
        }
        return null;
    }

    /// <summary>
    /// Reads Retry-After from a header lookup, preferring Azure's millisecond header.
    /// </summary>
    public static TimeSpan? FromHeaders(Func<string, string?> header)
    {
        if (double.TryParse(header("retry-after-ms"), System.Globalization.NumberStyles.Float,
                System.Globalization.CultureInfo.InvariantCulture, out var ms) && ms >= 0)
            return TimeSpan.FromMilliseconds(ms);
        return ParseRetryAfter(header("Retry-After"));
    }

    /// <summary>
    /// Parses an HTTP Retry-After header (seconds or HTTP-date). Null if missing or unparseable.
    /// </summary>
    public static TimeSpan? ParseRetryAfter(string? headerValue)
    {
        if (string.IsNullOrWhiteSpace(headerValue)) return null;

        if (int.TryParse(headerValue, out var seconds) && seconds >= 0)
            return TimeSpan.FromSeconds(seconds);

        if (DateTimeOffset.TryParse(headerValue, System.Globalization.CultureInfo.InvariantCulture,
                System.Globalization.DateTimeStyles.AssumeUniversal, out var when))
        {
            var delta = when - DateTimeOffset.UtcNow;
            return delta > TimeSpan.Zero ? delta : TimeSpan.Zero;
        }

        return null;
    }

    /// <summary>
    /// How long to wait before retry <paramref name="attempt"/> (1-based) after a 429.
    /// Honours the provider's Retry-After; without one, backs off 8s, 16s, 32s.
    /// Returns null when the provider asked for longer than <paramref name="maxWait"/>,
    /// meaning the caller should stop retrying this unit of work.
    /// </summary>
    public static TimeSpan? RateLimitDelay(int attempt, TimeSpan? retryAfter, TimeSpan maxWait)
    {
        if (retryAfter is { } asked)
            return asked > maxWait ? null : asked;

        var backoff = TimeSpan.FromSeconds(Math.Pow(2, Math.Max(1, attempt) + 2));
        return backoff > maxWait ? maxWait : backoff;
    }

    /// <summary>Exponential back-off for transient failures: 2s, 4s, 8s.</summary>
    public static TimeSpan TransientDelay(int attempt) =>
        TimeSpan.FromSeconds(Math.Pow(2, Math.Max(1, attempt)));

    private static int? StatusOf(Exception e) => e switch
    {
        HttpRequestException { StatusCode: { } code } => (int)code,
        ClientResultException cre when cre.Status > 0 => cre.Status,
        Azure.RequestFailedException rfe when rfe.Status > 0 => rfe.Status,
        _ => null
    };
}

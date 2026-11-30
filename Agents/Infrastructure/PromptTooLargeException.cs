using System.Globalization;

namespace CobolToQuarkusMigration.Agents.Infrastructure;

// The prompt does not fit the model, so the model never ran and no tokens were used. Sending the same
// prompt again cannot succeed, so callers stop instead of retrying or starting another repair round.
public sealed class PromptTooLargeException : Exception
{
    public string ModelId { get; }
    public int? PromptTokens { get; }
    public int? LimitTokens { get; }
    public bool TokensEstimated { get; }
    public bool SentToProvider { get; }

    public PromptTooLargeException(string modelId, int? promptTokens, int? limitTokens, bool tokensEstimated,
        bool sentToProvider, Exception? innerException = null)
        : base(Describe(modelId, promptTokens, limitTokens, tokensEstimated), innerException)
    {
        ModelId = modelId;
        PromptTokens = promptTokens;
        LimitTokens = limitTokens;
        TokensEstimated = tokensEstimated;
        SentToProvider = sentToProvider;
    }

    public static string Describe(string modelId, int? promptTokens, int? limitTokens, bool tokensEstimated)
    {
        var size = promptTokens is { } tokens
            ? string.Create(CultureInfo.InvariantCulture, $"{(tokensEstimated ? "~" : "")}{tokens:N0} tokens")
            : "size not reported";
        var limit = limitTokens is { } max
            ? string.Create(CultureInfo.InvariantCulture, $", limit {max:N0}")
            : string.Empty;
        return $"prompt too large for {modelId}: {size}{limit}";
    }
}

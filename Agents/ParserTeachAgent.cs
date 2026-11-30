using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Helpers;

namespace CobolToQuarkusMigration.Agents;

// Sends one teach-parser excerpt to the person's own endpoint. The caller builds both prompts; this only runs the call.
public sealed class ParserTeachAgent : AgentBase
{
    protected override string AgentName => "ParserTeachAgent";

    protected override bool AllowsAdaptiveRechunk => false;

    public ParserTeachAgent(IChatClient chatClient, ILogger<ParserTeachAgent> logger, string modelId)
        : base(chatClient, logger, modelId)
    {
    }

    // A call that still fails after the shared retries throws InvalidOperationException, which the teach loop reports.
    public async Task<string> AskAsync(string systemPrompt, string userPrompt, CancellationToken cancellationToken = default)
    {
        using var cancellation = AiLoopEvents.UseCancellation(cancellationToken);
        var (text, usedFallback, reason) = await ExecuteWithFallbackAsync(systemPrompt, userPrompt, "teach-parser");
        return usedFallback ? throw new InvalidOperationException(reason) : text;
    }
}

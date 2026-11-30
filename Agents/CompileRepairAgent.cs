using System.Globalization;
using System.Text;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;

namespace CobolToQuarkusMigration.Agents;

/// <summary>
/// Repairs one generated C# file from the compiler's errors and the project facts the planner
/// derived. A repair that drops a type it was not told to remove is rejected, because silencing an
/// error by deleting code is exactly the failure a compile gate must not reward.
/// </summary>
public sealed class CompileRepairAgent : AgentBase
{
    protected override string AgentName => "CompileRepairAgent";

    private CompileRepairAgent(ResponsesApiClient client, ILogger logger, string modelId,
        EnhancedLogger? enhancedLogger, ChatLogger? chatLogger, AppSettings? settings)
        : base(client, logger, modelId, enhancedLogger, chatLogger, null, settings) { }

    private CompileRepairAgent(IChatClient client, ILogger logger, string modelId,
        EnhancedLogger? enhancedLogger, ChatLogger? chatLogger, AppSettings? settings)
        : base(client, logger, modelId, enhancedLogger, chatLogger, null, settings) { }

    public static CompileRepairAgent Create(
        ResponsesApiClient? responsesClient, IChatClient? chatClient, ILogger logger, string modelId,
        EnhancedLogger? enhancedLogger = null, ChatLogger? chatLogger = null, AppSettings? settings = null) =>
        responsesClient != null
            ? new CompileRepairAgent(responsesClient, logger, modelId, enhancedLogger, chatLogger, settings)
            : new CompileRepairAgent(chatClient!, logger, modelId, enhancedLogger, chatLogger, settings);

    /// <summary>The repaired source, or <c>null</c> when no acceptable repair came back.</summary>
    public async Task<string?> RepairAsync(CompileRepairTask task, string source) =>
        (await RepairWithReasonAsync(task, source)).Repaired;

    // Error groups sent in the last call per file, so a file repaired in batches moves on when they are not fixed.
    private readonly System.Collections.Concurrent.ConcurrentDictionary<string, IReadOnlySet<string>> _lastBatch =
        new(StringComparer.Ordinal);

    // The reason travels back so the gate can tell the next round what was wrong with this answer.
    public async Task<(string? Repaired, string? Rejection)> RepairWithReasonAsync(CompileRepairTask task, string source)
    {
        var system = PromptLoader.LoadSectionValidated("CompileRepair", "System", new Dictionary<string, string>());
        var context = $"{task.File} [compile-repair]";
        var user = UserPrompt(task, source, task.Errors, null);
        var budget = PromptBudget();
        var tokens = ContextWindowBudget.EstimateTokens(system, user);
        if (budget.IsKnownLimit && !budget.Fits(tokens) && task.Errors.Count > 0)
            (context, user) = PlanBatch(task, source, system, budget, tokens);

        string response;
        bool usedFallback;
        string? reason;
        try
        {
            // Throws PromptTooLargeException: the gate stops repairing this file rather than asking again next round.
            (response, usedFallback, reason) = await ExecuteWithFallbackAsync(system, user, context, throwIfPromptTooLarge: true);
        }
        catch (PromptTooLargeException ex) when (ex.SentToProvider && PromptBudget().IsKnownLimit
                                                  && task.Errors.Count > 1 && !context.Contains(" batch ", StringComparison.Ordinal))
        {
            // The rejection taught the real limit; fewer errors at once is the only part of the prompt that can shrink.
            Logger.LogWarning("[{Agent}] {File} was rejected as too large ({Reason}); repairing it in batches.",
                AgentName, task.File, ex.Message);
            (context, user) = PlanBatch(task, source, system, PromptBudget(), ex.PromptTokens ?? tokens);
            (response, usedFallback, reason) = await ExecuteWithFallbackAsync(system, user, context, throwIfPromptTooLarge: true);
        }
        if (usedFallback || string.IsNullOrWhiteSpace(response))
        {
            Logger.LogWarning("[{Agent}] No repair for {File}: {Reason}", AgentName, task.File, reason ?? "empty response");
            return (null, "no repair came back (" + (reason ?? "empty response") + ")");
        }

        var repaired = GeneratedCSharpSyntax.FixAccessorTerminators(GeneratedCodeEntities.DecodeInCode(
            ConversionOutputGuard.ExtractFencedCode(response, "```csharp", "```c#", "```cs")));

        var rejection = Reject(source, repaired, task.MayRemove);
        if (rejection is not null)
        {
            Logger.LogWarning("[{Agent}] Rejected repair of {File}: {Reason}", AgentName, task.File, rejection);
            return (null, "it was rejected because " + rejection);
        }

        return (repaired, null);
    }

    private (string Context, string User) PlanBatch(CompileRepairTask task, string source, string system,
        ContextWindowBudget budget, int wholeTokens)
    {
        var groups = task.Errors.GroupBy(ErrorKey, StringComparer.Ordinal).Select(g => g.Key).ToList();
        int Measure(IEnumerable<string> keys)
        {
            var wanted = keys.ToHashSet(StringComparer.Ordinal);
            return ContextWindowBudget.EstimateTokens(system,
                UserPrompt(task, source, task.Errors.Where(e => wanted.Contains(ErrorKey(e))).ToList(), "batch 99/99"));
        }
        var (batches, tooLarge) = RepairBatchPlanner.Plan(groups, keys => (Measure(keys), false), budget.MaxPromptTokens, int.MaxValue);
        if (batches.Count == 0)
            throw new PromptTooLargeException(ModelId, Math.Min(wholeTokens, groups.Min(key => Measure([key]))),
                budget.SendLimitTokens, tokensEstimated: true, sentToProvider: false);
        if (tooLarge.Count > 0)
            Logger.LogWarning("[{Agent}] {File}: {Count} error group(s) too large to repair alone.", AgentName, task.File, tooLarge.Count);

        _lastBatch.TryGetValue(task.File, out var lastTried);
        var stillOpen = lastTried is not null && groups.Any(lastTried.Contains);
        var index = stillOpen ? Math.Max(0, batches.FindIndex(batch => !batch.Any(lastTried!.Contains))) : 0;
        var keys = batches[index];
        _lastBatch[task.File] = keys.ToHashSet(StringComparer.Ordinal);
        var batch = new RepairBatch(index + 1, batches.Count, keys);
        var wanted = keys.ToHashSet(StringComparer.Ordinal);
        Logger.LogInformation("[{Agent}] {File} {Batch}: {Errors} of {Total} error(s)", AgentName, task.File, batch.Label,
            task.Errors.Count(e => wanted.Contains(ErrorKey(e))), task.Errors.Count);
        return ($"{task.File} [compile-repair] {batch.Label}",
            UserPrompt(task, source, task.Errors.Where(e => wanted.Contains(ErrorKey(e))).ToList(), batch.Label));
    }

    // Line numbers move after each kept batch, so errors are grouped by what they say.
    private static string ErrorKey(CompilerDiagnostic error) => error.Code + ": " + error.Message;

    private static string UserPrompt(CompileRepairTask task, string source, IReadOnlyList<CompilerDiagnostic> errors, string? batch)
    {
        var instructions = batch is null ? task.Instructions
            : [.. task.Instructions, string.Create(CultureInfo.InvariantCulture,
                $"This file is repaired in batches ({batch}): fix only the errors listed here and leave the rest of the file as it is.")];
        return PromptLoader.LoadSectionValidated("CompileRepair", "User", new Dictionary<string, string>
        {
            ["File"] = task.File,
            ["Source"] = source,
            ["Errors"] = errors.Count == 0
                ? "  (none in this file; see PROJECT FACTS)"
                : string.Join(Environment.NewLine, errors.Select(e => $"  line {e.Line}, col {e.Column}: {e.Code}: {e.Message}")),
            ["Instructions"] = instructions.Count == 0
                ? "  (none)"
                : string.Join(Environment.NewLine, instructions.Select(i => "  • " + i)),
            ["Declarations"] = task.Declarations.Count == 0
                ? "  (none)"
                : string.Join(Environment.NewLine + Environment.NewLine, task.Declarations),
        });
    }

    /// <summary>Why a repair is unacceptable, or <c>null</c> when it may be written.</summary>
    public static string? Reject(string before, string after, IReadOnlySet<string> mayRemove)
    {
        if (string.IsNullOrWhiteSpace(after)) return "empty output";

        var kept = TypeNames(after);
        var lost = TypeNames(before).Where(t => !mayRemove.Contains(t) && !kept.Contains(t)).ToList();
        if (lost.Count > 0) return "removed type(s) it was not told to remove: " + string.Join(", ", lost);

        // Other files find these types by namespace; moving one breaks every reference to it.
        var namespacesAfter = Declarations(after).ToLookup(d => d.Name, d => d.Namespace);
        var moved = Declarations(before)
            .Where(d => kept.Contains(d.Name) && !namespacesAfter[d.Name].Contains(d.Namespace))
            .Select(d => $"{d.Name} ({d.Namespace})")
            .Distinct()
            .ToList();
        if (moved.Count > 0) return "moved type(s) out of their namespace: " + string.Join(", ", moved);

        var opens = after.Count(c => c == '{');
        var closes = after.Count(c => c == '}');
        if (opens != closes) return $"unbalanced braces ({opens}/{closes})";

        if (kept.Count == 0 && TypeNames(before).Count > 0 && mayRemove.Count == 0) return "no type declarations left";

        return null;
    }

    private static IReadOnlyList<TypeDeclaration> Declarations(string source) =>
        GeneratedTypeIndex.FromSources(new Dictionary<string, string> { ["f"] = source }).Declarations;

    private static HashSet<string> TypeNames(string source) =>
        Declarations(source).Select(d => d.Name).ToHashSet(StringComparer.Ordinal);
}

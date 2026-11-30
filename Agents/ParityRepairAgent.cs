using System.Text.Json;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging;

namespace CobolToQuarkusMigration.Agents;

public sealed record ParityRepairRequest(
    string Program, string Language, string Source,
    IReadOnlyDictionary<string, string> Files, ProgramParityResult Evidence,
    IReadOnlyList<Helpers.CompilerDiagnostic>? CompilerDiagnostics = null,
    IReadOnlyDictionary<string, string>? RelatedFiles = null,
    IReadOnlyList<RuntimeImplementationRequirement>? RuntimeRequirements = null,
    string? PreviousAttempt = null);

public sealed class ParityRepairAgent : AgentBase
{
    protected override string AgentName => "ParityRepairAgent";

    private ParityRepairAgent(IChatClient client, ILogger logger, string modelId, AppSettings settings)
        : base(client, logger, modelId, null, null, null, settings) { }

    private ParityRepairAgent(ResponsesApiClient client, ILogger logger, string modelId, AppSettings settings)
        : base(client, logger, modelId, null, null, null, settings) { }

    public static ParityRepairAgent Create(ResponsesApiClient? responses, IChatClient client,
        ILogger logger, string modelId, AppSettings settings) =>
        responses is null ? new(client, logger, modelId, settings) : new(responses, logger, modelId, settings);

    public async Task<IReadOnlyDictionary<string, string>?> RepairAsync(ParityRepairRequest request)
    {
        var system = PromptLoader.LoadSectionValidated("ParityRepair", "System", new Dictionary<string, string>());
        if (request.Language == "Java")
            system += "\n" + PromptLoader.LoadSectionValidated("ParityRepair", "Java", new Dictionary<string, string>
            {
                ["Framework"] = JavaGeneration.Framework(Settings?.ConversionSettings)
            });
        var baseSystem = system;
        var full = JsonSerializer.Serialize(request);
        var minimumTokens = Settings?.ParityRepair?.FocusedPromptMinTokens ?? ParityRepairFocus.DefaultMinimumPromptTokens;
        var focus = ParityRepairFocus.TryBuild(request, full, minimumTokens, out var wholeFileReason);
        if (focus is null)
        {
            Logger.LogDebug("Parity repair for {Program} sends whole files: {Reason}", request.Program, wholeFileReason);
        }
        else
        {
            system += "\n" + PromptLoader.LoadSectionValidated("ParityRepair", "Focused", new Dictionary<string, string>());
            Logger.LogInformation(
                "Parity repair for {Program} sends a focused prompt: ~{Focused} tokens instead of ~{Full} ({Saved}% smaller). COBOL paragraphs: {Paragraphs}. Full Java methods: {Methods}.",
                request.Program, focus.FocusedTokens, focus.FullTokens,
                100 - focus.FocusedTokens * 100 / Math.Max(1, focus.FullTokens),
                focus.Paragraphs.Count == 0 ? "none" : string.Join(", ", focus.Paragraphs),
                focus.FullMethods.Count == 0 ? "none" : string.Join(", ", focus.FullMethods));
        }
        MetricsSink.EmitAmbient(new
        {
            Event = "parity_repair_prompt",
            Program = request.Program,
            Mode = focus is null ? "whole-file" : "focused",
            FullTokens = focus?.FullTokens ?? TokenHelper.EstimateTokens(full),
            SentTokens = focus?.FocusedTokens ?? TokenHelper.EstimateTokens(full),
        });
        // Compile repair shares this agent but keeps the complexity-based tier.
        var tier = request.CompilerDiagnostics is { Count: > 0 } ? null : ReasoningTier(Settings?.ParityRepair?.ReasoningEffort);
        var reply = await AskAsync(request.Program, system, focus?.Request ?? full, tier);
        if (focus is null || reply is null) return reply;
        var merged = ParityRepairFocus.Merge(request.Files, reply, out var mergeReason);
        if (merged is null)
            Logger.LogWarning("Parity repair reply for {Program} could not be merged: {Reason}", request.Program, mergeReason);
        // An initializer block can only be placed by the model, so it is asked once for whole files.
        if (merged is null && mergeReason == ParityRepairFocus.InitializerReply)
            return await AskAsync(request.Program, baseSystem, full, tier);
        return merged;
    }

    // A prompt too large for the model ends repair for this program instead of failing the same way next round.
    private async Task<Dictionary<string, string>?> AskAsync(string program, string system, string request, string? tier)
    {
        var user = PromptLoader.LoadSectionValidated("ParityRepair", "User", new Dictionary<string, string>
        {
            ["Request"] = request
        });
        var (response, fallback, reason) = await ExecuteWithFallbackAsync(system, user, program, reasoningTier: tier,
            throwIfPromptTooLarge: true);
        if (fallback || string.IsNullOrWhiteSpace(response)
            || (!UseResponsesApi && !ProviderReportedNormalEnd(program)))
        {
            Logger.LogWarning("Parity repair produced no complete candidate for {Program}: {Reason}", program, reason);
            return null;
        }
        try
        {
            return JsonSerializer.Deserialize<Dictionary<string, string>>(
                ConversionOutputGuard.ExtractFencedCode(response, "```json"));
        }
        catch (JsonException ex)
        {
            Logger.LogWarning(ex, "Parity repair returned invalid JSON for {Program}", program);
            return null;
        }
    }

    // Null means "auto": the tier follows source complexity. Unknown values fall back to medium.
    internal string? ReasoningTier(string? configured)
    {
        var value = string.IsNullOrWhiteSpace(configured) ? "medium" : configured.Trim().ToLowerInvariant();
        if (value is "low" or "medium" or "high") return value;
        if (value == "auto") return null;
        Logger.LogWarning("ParityRepair.ReasoningEffort '{Value}' is not low, medium, high or auto; using medium.", configured);
        return "medium";
    }
}

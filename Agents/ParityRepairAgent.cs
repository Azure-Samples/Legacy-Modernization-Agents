using System.Globalization;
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
    string? PreviousAttempt = null,
    RepairBatch? Batch = null);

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

    // Batch keys last sent per file for compile repair, so a batch whose fix was not kept makes way for the next.
    private readonly System.Collections.Concurrent.ConcurrentDictionary<string, IReadOnlySet<string>> _lastCompileBatch =
        new(StringComparer.Ordinal);

    public async Task<IReadOnlyDictionary<string, string>?> RepairAsync(ParityRepairRequest request)
    {
        var system = PromptLoader.LoadSectionValidated("ParityRepair", "System", new Dictionary<string, string>());
        if (request.Language == "Java")
            system += "\n" + PromptLoader.LoadSectionValidated("ParityRepair", "Java", new Dictionary<string, string>
            {
                ["Framework"] = JavaGeneration.Framework(Settings?.ConversionSettings)
            });
        if (request.CompilerDiagnostics is { Count: > 0 })
            return await RepairCompileAsync(request, system);
        if (request.Batch is not null)
            return await RepairBatchAsync(request, system);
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
            system += "\n" + Section("Focused");
            Logger.LogInformation(
                "Parity repair for {Program} sends a focused prompt: ~{Focused} tokens instead of ~{Full} ({Saved}% smaller). COBOL paragraphs: {Paragraphs}. Full Java methods: {Methods}.",
                request.Program, focus.FocusedTokens, focus.FullTokens,
                100 - focus.FocusedTokens * 100 / Math.Max(1, focus.FullTokens),
                focus.Paragraphs.Count == 0 ? "none" : string.Join(", ", focus.Paragraphs),
                focus.FullMethods.Count == 0 ? "none" : string.Join(", ", focus.FullMethods));
        }
        var prompt = focus?.Request ?? full;
        var budget = PromptBudget();
        var promptTokens = ContextWindowBudget.EstimateTokens(system, prompt);
        if (ParityRepairFocus.CanBatch(request))
        {
            // A limit the operator set or the provider stated is known to be exceeded, so the prompt is not sent.
            if (budget.IsKnownLimit && !budget.Fits(promptTokens))
                throw PlanBatches(request, baseSystem, budget.MaxPromptTokens, string.Create(CultureInfo.InvariantCulture,
                    $"~{promptTokens:N0} prompt tokens, {budget.ModelId} allows {budget.MaxPromptTokens:N0}"));
            if (focus is { LeftOut.Count: > 0 })
                throw PlanBatches(request, baseSystem, budget.MaxPromptTokens, string.Create(CultureInfo.InvariantCulture,
                    $"the COBOL for {focus.LeftOut.Count} gap(s) did not fit one focused prompt"));
        }
        MetricsSink.EmitAmbient(new
        {
            Event = "parity_repair_prompt",
            Program = request.Program,
            Mode = focus is null ? "whole-file" : "focused",
            FullTokens = focus?.FullTokens ?? TokenHelper.EstimateTokens(full),
            SentTokens = focus?.FocusedTokens ?? TokenHelper.EstimateTokens(full),
        });
        var tier = ReasoningTier(Settings?.ParityRepair?.ReasoningEffort);
        Dictionary<string, string>? reply;
        try { reply = await AskAsync(request.Program, system, prompt, tier); }
        catch (PromptTooLargeException ex) when (ex.SentToProvider && request.Evidence.Gaps.Count > 1
                                                  && ParityRepairFocus.CanBatch(request))
        {
            // The rejection may have taught the real limit; without one, each batch gets half the rejected prompt.
            var learned = PromptBudget();
            throw PlanBatches(request, baseSystem, learned.IsKnownLimit ? learned.MaxPromptTokens : promptTokens / 2, ex.Message);
        }
        if (focus is null || reply is null) return reply;
        var merged = ParityRepairFocus.Merge(request.Files, reply, out var mergeReason);
        if (merged is null)
            Logger.LogWarning("Parity repair reply for {Program} could not be merged: {Reason}", request.Program, mergeReason);
        // An initializer block can only be placed by the model, so it is asked once for whole files.
        if (merged is null && mergeReason == ParityRepairFocus.InitializerReply)
            return await AskAsync(request.Program, baseSystem, full, tier);
        return merged;
    }

    private string Section(string name) =>
        PromptLoader.LoadSectionValidated("ParityRepair", name, new Dictionary<string, string>());

    // Splits the gaps into batches that each fit maxPromptTokens with nothing left out of the excerpt.
    private RepairBatchesRequiredException PlanBatches(ParityRepairRequest request, string baseSystem,
        int maxPromptTokens, string reason)
    {
        var maxBatches = Math.Max(1, Settings?.ParityRepair?.MaxBatches ?? RepairBatchPlanner.DefaultMaxBatches);
        var types = new Dictionary<string, ParityRepairFocus.JavaType?>(StringComparer.Ordinal);
        var gaps = ParityRepairFocus.OrderGaps(request.Evidence);
        var (batches, tooLarge) = RepairBatchPlanner.Plan(gaps, subset =>
        {
            var scoped = ParityRepairFocus.ForGaps(request, subset) with { Batch = new RepairBatch(1, maxBatches, []) };
            var (system, prompt, _, leftOut) = BatchPrompt(scoped, baseSystem, types);
            return (ContextWindowBudget.EstimateTokens(system, prompt), leftOut);
        }, maxPromptTokens, maxBatches);
        // Planning to the same single batch would send the rejected prompt again; halves at least shrink it.
        if (batches.Count == 1 && batches[0].Count == gaps.Count && gaps.Count > 1)
            batches = [gaps.Take(gaps.Count / 2).ToList(), gaps.Skip(gaps.Count / 2).ToList()];
        Logger.LogWarning(
            "Parity repair for {Program} is split into {Batches} batch(es) ({Reason}); {TooLarge} gap(s) too large to repair alone.",
            request.Program, batches.Count, reason, tooLarge.Count);
        return new RepairBatchesRequiredException(
            batches.Select(batch => (IReadOnlyList<string>)batch.Select(ParityRepairFocus.GapKey).ToList()).ToList(),
            tooLarge.Select(ParityRepairFocus.GapKey).ToList(), reason);
    }

    // Focused when the Java can be read member by member; otherwise whole files with only the batch's COBOL.
    private (string System, string Prompt, bool Focused, bool LeftOut) BatchPrompt(ParityRepairRequest scoped,
        string baseSystem, Dictionary<string, ParityRepairFocus.JavaType?>? types)
    {
        var batchSection = "\n" + Section("Batch");
        var focus = ParityRepairFocus.TryBuildBatch(scoped, types, out _);
        if (focus is not null)
            return (baseSystem + "\n" + Section("Focused") + batchSection, focus.Request, true, focus.LeftOut.Count > 0);
        var (request, leftOut) = ParityRepairFocus.BuildWholeFileBatch(scoped);
        return (baseSystem + batchSection, request, false, leftOut.Count > 0);
    }

    private async Task<IReadOnlyDictionary<string, string>?> RepairBatchAsync(ParityRepairRequest request, string baseSystem)
    {
        var batch = request.Batch!;
        var keys = batch.Keys.ToHashSet(StringComparer.Ordinal);
        var gaps = ParityRepairFocus.OrderGaps(request.Evidence).Where(gap => keys.Contains(ParityRepairFocus.GapKey(gap))).ToList();
        if (gaps.Count == 0) return null;
        var scoped = ParityRepairFocus.ForGaps(request, gaps);
        var (system, prompt, focused, _) = BatchPrompt(scoped, baseSystem, null);
        var promptTokens = ContextWindowBudget.EstimateTokens(system, prompt);
        var budget = PromptBudget();
        if (gaps.Count > 1 && budget.IsKnownLimit && !budget.Fits(promptTokens))
            throw PlanBatches(scoped, baseSystem, budget.MaxPromptTokens, "the batch no longer fits");
        MetricsSink.EmitAmbient(new
        {
            Event = "parity_repair_prompt",
            Program = request.Program,
            Mode = focused ? "focused" : "whole-file",
            Batch = batch.Label,
            FullTokens = TokenHelper.EstimateTokens(JsonSerializer.Serialize(request)),
            SentTokens = TokenHelper.EstimateTokens(prompt),
        });
        var context = $"{request.Program} {batch.Label}";
        var tier = ReasoningTier(Settings?.ParityRepair?.ReasoningEffort);
        Dictionary<string, string>? reply;
        try { reply = await AskAsync(context, system, prompt, tier); }
        catch (PromptTooLargeException ex) when (ex.SentToProvider && gaps.Count > 1)
        {
            var learned = PromptBudget();
            throw PlanBatches(scoped, baseSystem, learned.IsKnownLimit ? learned.MaxPromptTokens : promptTokens / 2, ex.Message);
        }
        if (!focused || reply is null) return reply;
        var merged = ParityRepairFocus.Merge(request.Files, reply, out var mergeReason);
        if (merged is null)
            Logger.LogWarning("Parity repair reply for {Context} could not be merged: {Reason}", context, mergeReason);
        return merged;
    }

    // Whole files while they fit. A file too large for the model is repaired one group of erroring
    // members per call; the gate's build checks it, and the next round asks for the next group.
    private async Task<IReadOnlyDictionary<string, string>?> RepairCompileAsync(ParityRepairRequest request, string system)
    {
        var full = JsonSerializer.Serialize(request);
        var budget = PromptBudget();
        var fullTokens = ContextWindowBudget.EstimateTokens(system, full);
        if (!budget.IsKnownLimit || budget.Fits(fullTokens))
        {
            try { return await AskAsync(request.Program, system, full, null); }
            catch (PromptTooLargeException ex) when (ex.SentToProvider && PromptBudget().IsKnownLimit
                                                      && ParityRepairFocus.ReadCompileFocus(request) is not null)
            {
                budget = PromptBudget();
                Logger.LogWarning("Compile repair for {Program} was rejected as too large ({Reason}); repairing it in batches.",
                    request.Program, ex.Message);
            }
        }

        var focus = ParityRepairFocus.ReadCompileFocus(request)
            ?? throw new PromptTooLargeException(ModelId, fullTokens, budget.SendLimitTokens, tokensEstimated: true,
                sentToProvider: false);
        var focusedSystem = system + "\n" + Section("FocusedCompile");
        var groups = focus.Errors.Select(e => e.Key).Distinct(StringComparer.Ordinal).ToList();
        int Measure(IReadOnlyCollection<string> keys) => ContextWindowBudget.EstimateTokens(focusedSystem,
            ParityRepairFocus.BuildCompileRequest(request with { Batch = new RepairBatch(1, groups.Count, []) }, focus, keys));
        var (batches, tooLarge) = RepairBatchPlanner.Plan(groups, keys => (Measure([.. keys]), false),
            budget.MaxPromptTokens, int.MaxValue);
        if (tooLarge.Count > 0)
            Logger.LogWarning("Compile repair for {Program}: {Count} member(s) too large to repair alone: {Members}",
                request.Program, tooLarge.Count, string.Join(", ", tooLarge));
        if (batches.Count == 0)
            throw new PromptTooLargeException(ModelId, groups.Min(key => Measure([key])), budget.SendLimitTokens,
                tokensEstimated: true, sentToProvider: false);

        var file = focus.Path;
        _lastCompileBatch.TryGetValue(file, out var lastTried);
        var index = request.PreviousAttempt is null || lastTried is null ? 0
            : Math.Max(0, batches.FindIndex(batch => !batch.Any(lastTried.Contains)));
        var keys = batches[index];
        _lastCompileBatch[file] = keys.ToHashSet(StringComparer.Ordinal);
        var batch = new RepairBatch(index + 1, batches.Count, keys);
        var prompt = ParityRepairFocus.BuildCompileRequest(request with { Batch = batch }, focus, keys);
        var context = $"{request.Program} {batch.Label}";
        Logger.LogInformation("Compile repair for {Context}: {Errors} error(s) in {Members}",
            context, focus.Errors.Count(e => keys.Contains(e.Key)), string.Join(", ", keys));
        var reply = await AskAsync(context, focusedSystem, prompt, null);
        if (reply is null) return null;
        var merged = ParityRepairFocus.Merge(request.Files, reply, out var mergeReason);
        if (merged is null)
            Logger.LogWarning("Compile repair reply for {Context} could not be merged: {Reason}", context, mergeReason);
        return merged;
    }

    // A prompt too large for the model ends repair for this program instead of failing the same way next round.
    private async Task<Dictionary<string, string>?> AskAsync(string context, string system, string request, string? tier)
    {
        var user = PromptLoader.LoadSectionValidated("ParityRepair", "User", new Dictionary<string, string>
        {
            ["Request"] = request
        });
        var (response, fallback, reason) = await ExecuteWithFallbackAsync(system, user, context, reasoningTier: tier,
            throwIfPromptTooLarge: true);
        if (fallback || string.IsNullOrWhiteSpace(response)
            || (!UseResponsesApi && !ProviderReportedNormalEnd(context)))
        {
            Logger.LogWarning("Parity repair produced no complete candidate for {Program}: {Reason}", context, reason);
            return null;
        }
        try
        {
            return JsonSerializer.Deserialize<Dictionary<string, string>>(
                ConversionOutputGuard.ExtractFencedCode(response, "```json"));
        }
        catch (JsonException ex)
        {
            Logger.LogWarning(ex, "Parity repair returned invalid JSON for {Program}", context);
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

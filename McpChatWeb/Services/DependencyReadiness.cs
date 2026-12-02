using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using Microsoft.Extensions.Logging.Abstractions;

namespace McpChatWeb.Services;

public sealed record DependencyReadiness(
    IReadOnlyList<ProgramConversionPlan> Programs, string SourceFolder, string FactsFolder,
    DateTime CheckedAt, string? SelectionError = null)
{
    // Repository-relative source folder, the form launch and selection requests accept back;
    // SourceFolder is absolute and may hold characters the launch path validation rejects.
    public string? SourceFolderId { get; init; }

    // The default assisted assessment: Verified, Converted with assumptions, Blocked or Skipped per program.
    public AssistedConversionPlan? Assisted { get; init; }
    public string? AssistedSelectionError { get; init; }

    public bool AssistedAllowed => Assisted is { } plan && plan.Programs.Any(p => AssistedLabels.Converts(p.Label))
        && SelectionError is null && AssistedSelectionError is null;

    public bool StrictAllowed => Programs.Count > 0
        && Programs.All(p => p.Status == "eligible") && SelectionError is null;
    public bool DraftAllowed => Programs.Any(p => p.Status == "eligible") && SelectionError is null;

    public bool Allows(string mode) => mode switch
    {
        "assisted" => AssistedAllowed,
        "strict" => StrictAllowed,
        "draft" => DraftAllowed,
        "partial" => true,
        _ => false
    };

    public string BlockedMessageFor(string mode) => mode == "assisted"
        ? SelectionError ?? AssistedSelectionError
          ?? "Conversion will not start: the dependency evidence blocks or skips (low confidence) every selected program. "
          + "Each program lists what is wrong, where, why and how to fix it."
        : BlockedMessage;

    public string BlockedMessage => SelectionError
        ?? "Conversion will not start: the selected programs lack valid program dependency evidence. "
        + "Review the per-program blockers, supply the real inputs and regenerate matching parser evidence and facts. "
        + "Parsed structure alone does not establish dependency readiness.";

    // Every file the assessment hash-checks through recorded evidence: the bound export and each
    // resolved definition (profiles and runtime contracts included), wherever they live.
    public static IEnumerable<string> ReferencedInputs(DependencyReadiness readiness)
    {
        var paths = new List<string>();
        foreach (var plan in readiness.Programs)
        {
            try
            {
                if (DependencyEvidenceGate.LoadEvidence(readiness.FactsFolder, plan.Program, readiness.SourceFolder) is not { } evidence) continue;
                if (!string.IsNullOrWhiteSpace(evidence.ExportPath)) paths.Add(evidence.ExportPath);
                paths.AddRange(evidence.Definitions.Select(d => d.Path).Where(p => !string.IsNullOrWhiteSpace(p)));
            }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException
                or System.Text.Json.JsonException or ArgumentException or NotSupportedException) { }
        }
        return paths;
    }

    public static async Task<DependencyReadiness> AssessAsync(
        string sourceRoot, string factsRoot, IReadOnlyList<string>? selectors = null,
        CancellationToken ct = default)
    {
        var scope = EstateEvidenceScope.Resolve(sourceRoot, factsRoot, selectors);
        if (scope.Widened) sourceRoot = scope.SourceRoot;
        var files = (await new FileHelper(NullLogger<FileHelper>.Instance)
                .ScanDirectoryForCobolFilesAsync(sourceRoot))
            .Where(file => !file.IsCopybook).ToList();
        ct.ThrowIfCancellationRequested();
        if (scope.Widened || selectors is { Count: > 0 })
        {
            files = ProgramSelection.Apply(files, scope.Widened ? scope.Selection : selectors, out var unmatched);
            if (unmatched.Count > 0)
                throw new ArgumentException($"Selected programs are not present: {string.Join(", ", unmatched)}.");
        }
        var gate = new DependencyEvidenceGate(factsRoot);
        var plans = DraftConversionPlanner.Assess(gate, factsRoot, files, sourceRoot,
            propagateSelectedCallees: selectors is not null).Programs;
        string? error = null;
        if (selectors is not null)
        {
            var eligible = plans.Where(p => p.Status == "eligible").Select(p => p.Program)
                .ToHashSet(StringComparer.Ordinal);
            var selected = files.Where(file => eligible.Contains(DependencyEvidenceGate.Identity(file, sourceRoot))).ToList();
            if (selected.Count > 0)
            {
                try { gate.RequireVerified(selected, sourceRoot); }
                catch (InvalidDataException ex) { error = ex.Message; }
            }
        }
        var conversion = new CobolToQuarkusMigration.Models.ConversionSettings();
        var assisted = AssistedConversionPlanner.Assess(gate, factsRoot, files, sourceRoot,
            new AssistedThresholds(conversion.AssumptionLimit, conversion.AssumptionShare));
        string? assistedError = null;
        if (selectors is not null)
        {
            var converting = assisted.Converting.Select(p => p.Program).ToHashSet(StringComparer.Ordinal);
            var selected = files.Where(file => converting.Contains(DependencyEvidenceGate.Identity(file, sourceRoot))).ToList();
            if (selected.Count > 0)
            {
                AssistedConversionScope.Set(assisted);
                try { gate.RequireVerified(selected, sourceRoot); }
                catch (InvalidDataException ex) { assistedError = ex.Message; }
                finally { AssistedConversionScope.Clear(); }
            }
        }
        return new(plans, sourceRoot, factsRoot, DateTime.UtcNow, error)
        {
            Assisted = assisted,
            AssistedSelectionError = assistedError,
        };
    }
}

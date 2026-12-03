using CobolToQuarkusMigration.Agents.Infrastructure.Facts;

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

    public EstateReadiness ToEstateReadiness() =>
        new(Programs, SourceFolder, FactsFolder, CheckedAt, SelectionError)
        {
            SourceFolderId = SourceFolderId,
            Assisted = Assisted,
            AssistedSelectionError = AssistedSelectionError,
        };

    public static DependencyReadiness FromEstateReadiness(EstateReadiness core) =>
        new(core.Programs, core.SourceFolder, core.FactsFolder, core.CheckedAt, core.SelectionError)
        {
            SourceFolderId = core.SourceFolderId,
            Assisted = core.Assisted,
            AssistedSelectionError = core.AssistedSelectionError,
        };

    // Every file the assessment hash-checks through recorded evidence: the bound export and each
    // resolved definition (profiles and runtime contracts included), wherever they live.
    public static IEnumerable<string> ReferencedInputs(DependencyReadiness readiness) =>
        EstateReadiness.ReferencedInputs(
            readiness.SourceFolder,
            readiness.FactsFolder,
            readiness.Programs.Select(p => p.Program));

    public static async Task<DependencyReadiness> LoadOrAssessAsync(
        string repoRoot, string sourceRoot, string factsRoot,
        CancellationToken ct = default, bool forceRefresh = false) =>
        FromEstateReadiness(await EstateReadinessSnapshot.LoadOrAssessAsync(
            repoRoot, sourceRoot, factsRoot, ct, forceRefresh));

    public static async Task<DependencyReadiness> AssessAsync(
        string sourceRoot, string factsRoot, IReadOnlyList<string>? selectors = null,
        CancellationToken ct = default) =>
        FromEstateReadiness(await EstateReadiness.AssessAsync(sourceRoot, factsRoot, selectors, ct));
}

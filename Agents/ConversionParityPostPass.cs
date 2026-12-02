// Post-conversion parity check. Runs after files are written so it can see the diagnostic
// stubs ConversionOutputGuard produces at write time.

using System.Globalization;
using System.Text;
using System.Text.Json;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using Microsoft.Extensions.Logging;

namespace CobolToQuarkusMigration.Agents;

public static class ConversionParityPostPass
{
    public const string ArtifactName = "conversion-parity.json";
    public const int LowScoreExitCode = 4;

    public const string MaxParallelRepairsVariable = "PARITY_REPAIR_MAX_PARALLEL";

    private const double DefaultThreshold = 0.75;
    private const int DefaultMaxParallelRepairs = 4;
    private const string CarryNotePrefix = "Carried unchanged from ";

    internal static bool IsCarryNote(string note) =>
        note.StartsWith(CarryNotePrefix, StringComparison.Ordinal);

    public static async Task<string> RunAsync(
        IEnumerable<CodeFile> generatedFiles,
        string outputFolder,
        string targetLanguage,
        ILogger? logger = null,
        IEnumerable<string>? sourcePrograms = null,
        string? repositoryRoot = null,
        Func<ParityRepairRequest, Task<IReadOnlyDictionary<string, string>?>>? repair = null,
        string? sourceDirectory = null,
        bool applyGate = true,
        bool preserveRepairHistory = false,
        CancellationToken cancellationToken = default)
    {
        var repoRoot = repositoryRoot ?? RepositoryRootLocator.Find();
        if (repoRoot is null)
        {
            logger?.LogWarning("[ConversionParity] Repo root not found (no REPO_ROOT, no doctor.sh above the binaries or working directory); parity check skipped.");
            return string.Empty;
        }
        var sourceFolder = sourceDirectory ?? Environment.GetEnvironmentVariable("COBOL_SOURCE_FOLDER") ?? "source";
        var sourceRoot = Path.GetFullPath(Path.Combine(repoRoot, sourceFolder));
        string Identity(string path) => SourcePathHelper.RelativeToSource(path, sourceRoot);
        string FileIdentity(CodeFile file) => Identity(
            string.IsNullOrWhiteSpace(file.OriginalSourcePath) ? file.OriginalCobolFileName : file.OriginalSourcePath);
        var files = generatedFiles
            .Where(f => !string.IsNullOrWhiteSpace(f.FilePath))
            .ToList();
        var activePlan = AssistedConversionScope.Plan;
        var hasCarried = activePlan is { NothingToConvert: false }
            && (activePlan.Carried.Count > 0 || activePlan.CarriedFiles.Count > 0);
        Directory.CreateDirectory(outputFolder);
        await File.WriteAllTextAsync(Path.Combine(outputFolder, "generated-source-map.json"),
            JsonSerializer.Serialize(files.Select(file => new
            {
                source = FileIdentity(file),
                generated = Path.GetRelativePath(outputFolder, file.FilePath).Replace('\\', '/'),
                kind = Helpers.SourceTypeRegistry.IsCopybook(FileIdentity(file))
                    ? "copybook" : "program"
            }), new JsonSerializerOptions { WriteIndented = true }), cancellationToken);
        if (activePlan is { NothingToConvert: false } && activePlan.CarriedFiles.Count > 0)
            GeneratedSourceMap.Merge(outputFolder, activePlan.CarriedFiles);

        var namedPrograms = (sourcePrograms ?? Enumerable.Empty<string>())
            .Where(p => !string.IsNullOrWhiteSpace(p))
            .Select(Identity)
            .ToList();

        // Legacy outputs without path metadata must not silently merge ambiguous basenames.
        var ambiguousPrograms = namedPrograms
            .GroupBy(p => p, StringComparer.OrdinalIgnoreCase)
            .Where(g => g.Count() > 1)
            .ToDictionary(g => g.Key, g => g.Count(), StringComparer.OrdinalIgnoreCase);

        var expectedPrograms = namedPrograms
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToList();

        if (files.Count == 0 && expectedPrograms.Count == 0 && !hasCarried) return string.Empty;

        var threshold = ReadThreshold(logger);
        var gate = ReadGate(logger);
        var factsDir = ConversionEligibility.FactsDirectory(repoRoot);

        var provider = new StructuralContextProvider(repoRoot, sourceFolder, fallbackToAi: false);
        var stubCopybooks = StubCopybookCatalog.Load(repoRoot, sourceFolder);
        if (stubCopybooks.Copybooks.Count > 0)
        {
            logger?.LogWarning(
                "[ConversionParity] {Count} stub copybook(s) in use ({Names}); field-level parity is " +
                "measured against incomplete evidence.",
                stubCopybooks.Copybooks.Count, string.Join(", ", stubCopybooks.Copybooks));
        }
        var results = new List<ProgramParityResult>();

        var unmapped = files.Where(f => string.IsNullOrWhiteSpace(FileIdentity(f))).ToList();
        var conflictingOutputs = files.GroupBy(file => Path.GetFullPath(file.FilePath))
            .Where(group => group.Select(FileIdentity).Distinct(StringComparer.OrdinalIgnoreCase).Count() > 1)
            .Select(group => group.Key).ToHashSet(StringComparer.Ordinal);
        foreach (var file in unmapped)
        {
            results.Add(NotEvaluated(
                Path.GetFileName(file.FilePath!),
                file.FilePath,
                "Generated file could not be mapped back to a COBOL source program."));
        }

        // Chunked assembly emits one file per generated class, all carrying the same source
        // program. Scoring them individually would report a correct split as several failures.
        var byProgram = files
            .Where(f => !string.IsNullOrWhiteSpace(FileIdentity(f)))
            .GroupBy(FileIdentity, StringComparer.OrdinalIgnoreCase)
            .ToList();

        var converted = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

        // Checking is fast and stays in order; repairs run in the background, at most
        // maxParallel at a time, and each one touches only its own program's files.
        var maxParallel = repair is null ? 1 : ReadMaxParallelRepairs(logger);
        using var repairSlots = new SemaphoreSlim(maxParallel);
        using var repairCancellation = CancellationTokenSource.CreateLinkedTokenSource(cancellationToken);
        var programResults = new List<Task<ProgramParityResult>>();
        var finished = 0;
        void Finish() => Interlocked.Increment(ref finished);

        async Task<ProgramParityResult> RepairInBackgroundAsync(
            ProgramParityResult measured, IGrouping<string, CodeFile> group, int position, string sourcePath,
            string generatedFile, StructuralContext? context, ProgramFacts? facts)
        {
            var program = group.Key;
            var token = repairCancellation.Token;
            await repairSlots.WaitAsync(token);
            try
            {
                var source = await File.ReadAllTextAsync(sourcePath, token);
                var current = new Dictionary<string, string>();
                foreach (var file in group) current[file.FilePath] = await File.ReadAllTextAsync(file.FilePath, token);
                AiLoopEvents.ProgressUpdate(Volatile.Read(ref finished), byProgram.Count,
                    string.Create(CultureInfo.InvariantCulture,
                        $"Repairing {Path.GetFileName(program)} ({position} of {byProgram.Count}, score {measured.Score:0.00} below {threshold:0.00})"));
                var repaired = await RepairAsync(measured, source, current, targetLanguage, threshold,
                    repair!, candidate => ConversionParityValidator.Evaluate(
                        program, generatedFile, string.Join("\n", candidate.Values), context, facts, stubCopybooks),
                    logger, token, detail => AiLoopEvents.ProgressUpdate(Volatile.Read(ref finished), byProgram.Count,
                        string.Create(CultureInfo.InvariantCulture, $"{detail} ({position} of {byProgram.Count})")));
                foreach (var file in group) file.Content = await File.ReadAllTextAsync(file.FilePath, token);
                Finish();
                AiLoopEvents.ProgressUpdate(Volatile.Read(ref finished), byProgram.Count,
                    string.Create(CultureInfo.InvariantCulture,
                        $"Repaired {Path.GetFileName(program)} ({position} of {byProgram.Count}, score {measured.Score:0.00} -> {repaired.Score:0.00})"));
                return repaired;
            }
            catch (Exception ex) when (ex is not OperationCanceledException)
            {
                // One failed repair ends the pass, as it did when repairs ran one at a time.
                repairCancellation.Cancel();
                throw;
            }
            finally { repairSlots.Release(); }
        }

        var checkedPrograms = 0;
        try
        {
            foreach (var group in byProgram)
            {
                var program = group.Key;
                converted.Add(program);
                checkedPrograms++;
                AiLoopEvents.ProgressUpdate(Volatile.Read(ref finished), byProgram.Count, $"Checking {Path.GetFileName(program)} ({checkedPrograms} of {byProgram.Count})");
                cancellationToken.ThrowIfCancellationRequested();
                if (group.Any(file => conflictingOutputs.Contains(Path.GetFullPath(file.FilePath))))
                {
                    var reason = "The same generated output path is assigned to multiple source identities; " +
                        "the overwritten output cannot be attributed or repaired safely.";
                    logger?.LogError("Parity not evaluated for {Program}: {Reason}", program, reason);
                    programResults.Add(Task.FromResult(NotEvaluated(program, DescribeFiles(group), reason)));
                    Finish();
                    continue;
                }

                if (ambiguousPrograms.TryGetValue(program, out var shareCount))
                {
                    programResults.Add(Task.FromResult(NotEvaluated(
                        program, DescribeFiles(group),
                        $"{shareCount} source programs share the file name '{program}'. Generated files " +
                        "record only the source file name, so their output cannot be told apart and " +
                        "parity would be measured against the wrong program.")));
                    Finish();
                    continue;
                }

                var parts = new List<string>();
                var readFailures = new List<string>();
                foreach (var file in group)
                {
                    try
                    {
                        parts.Add(await File.ReadAllTextAsync(file.FilePath!));
                    }
                    catch (Exception ex)
                    {
                        logger?.LogDebug(ex, "[ConversionParity] Could not read {File}", file.FilePath);
                        readFailures.Add($"{Path.GetFileName(file.FilePath)}: {ex.Message}");
                    }
                }

                var generatedFile = DescribeFiles(group);
                if (parts.Count == 0)
                {
                    programResults.Add(Task.FromResult(NotEvaluated(
                        program, generatedFile,
                        $"No generated file could be read ({string.Join("; ", readFailures)}).")));
                    Finish();
                    continue;
                }

                StructuralContext? context = null;
                try
                {
                    context = await provider.GetAsync(program);
                }
                catch (Exception ex)
                {
                    logger?.LogDebug(ex, "[ConversionParity] No structural context for {Program}", program);
                }

                var facts = ProgramFactsArtifactLocator.TryLoad(factsDir, program);
                var code = string.Join("\n", parts);
                var result = ConversionParityValidator.Evaluate(
                    program, generatedFile, code, context, facts, stubCopybooks);
                if (repair is not null && readFailures.Count == 0 && Fails(result, threshold))
                {
                    var sourcePath = Path.GetFullPath(Path.Combine(sourceRoot, SourcePathHelper.ToOsRelativePath(program)));
                    if (File.Exists(sourcePath))
                    {
                        programResults.Add(RepairInBackgroundAsync(
                            result, group, checkedPrograms, sourcePath, generatedFile, context, facts));
                        continue;
                    }
                    logger?.LogWarning("Parity repair skipped: authoritative source not found for {Program}", program);
                }
                programResults.Add(Task.FromResult(result));
                Finish();
            }
        }
        catch
        {
            // Do not leave repairs writing files after this pass has given up.
            repairCancellation.Cancel();
            try { await Task.WhenAll(programResults); } catch { }
            throw;
        }

        results.AddRange(await Task.WhenAll(programResults));

        // A source that produced no output at all is the worst parity failure there is, and it
        // is invisible if the report only walks generated files.
        foreach (var program in expectedPrograms.Where(p => !converted.Contains(p)))
        {
            results.Add(NoOutput(program, ambiguousPrograms.TryGetValue(program, out var n) ? n : 1));
        }

        if (hasCarried)
        {
            var carriedResults = await CollectCarriedResultsAsync(
                activePlan!, outputFolder, sourceRoot, factsDir, targetLanguage, threshold,
                provider, stubCopybooks, converted, repair, Identity, logger, cancellationToken);
            results.AddRange(carriedResults);
        }

        if (preserveRepairHistory)
        {
            var previous = JsonSerializer.Deserialize<ConversionParityReport>(
                await File.ReadAllTextAsync(Path.Combine(outputFolder, ArtifactName), cancellationToken))
                ?? throw new InvalidOperationException("Cannot revalidate a missing parity report.");
            var history = previous.Programs.ToDictionary(program => program.Program, StringComparer.OrdinalIgnoreCase);
            results = results.Select(result =>
                history.TryGetValue(result.Program, out var old) && (!HasCarryNote(old) || HasCarryNote(result))
                    ? result with
                    {
                        RepairAttempts = old.RepairAttempts, AcceptedRepairs = old.AcceptedRepairs, RepairNote = old.RepairNote,
                        RepairBatches = old.RepairBatches, TooLargeToRepair = old.TooLargeToRepair,
                    }
                    : result).ToList();
        }
        var report = BuildReport(results, targetLanguage, threshold, gate);
        await WriteArtifactAsync(report, outputFolder, logger);
        AiLoopEvents.ProgressUpdate(byProgram.Count, byProgram.Count,
            string.Create(CultureInfo.InvariantCulture,
                $"{report.Programs.Count - report.BelowThresholdCount - report.NotEvaluatedCount} of {report.Programs.Count} program(s) at or above {threshold:0.00}")
            + (report.NotEvaluatedCount > 0 ? $", {report.NotEvaluatedCount} not evaluated" : ""));

        if (applyGate && gate == ParityGate.Stop && report.BelowThresholdCount > 0)
        {
            if (Environment.ExitCode == 0) Environment.ExitCode = LowScoreExitCode;
            logger?.LogError(
                "[ConversionParity] {Count} program(s) failed parity (MIN_PROGRAM_SCORE={Threshold}); ON_LOW_SCORE=stop failed with process exit code {Code}.",
                report.BelowThresholdCount, threshold, Environment.ExitCode);
        }
        else if (applyGate && gate == ParityGate.Stop && report.NotEvaluatedCount > 0)
        {
            // Measured neighbors cannot turn a source with missing evidence into a strict pass.
            if (Environment.ExitCode == 0) Environment.ExitCode = LowScoreExitCode;
            logger?.LogError(
                "[ConversionParity] {Count} program(s) could not be evaluated; ON_LOW_SCORE=stop failed with process exit code {Code}.",
                report.NotEvaluatedCount, Environment.ExitCode);
        }

        return BuildMarkdown(report);
    }

    private static string DescribeFiles(IEnumerable<CodeFile> group)
    {
        var names = group.Select(f => Path.GetFileName(f.FilePath!)).OrderBy(n => n).ToList();
        return names.Count == 1 ? names[0] : $"{names[0]} (+{names.Count - 1} more)";
    }

    internal static async Task<ProgramParityResult> RepairAsync(
        ProgramParityResult result, string source, Dictionary<string, string> current,
        string language, double threshold,
        Func<ParityRepairRequest, Task<IReadOnlyDictionary<string, string>?>> repair,
        Func<IReadOnlyDictionary<string, string>, ProgramParityResult> evaluate,
        ILogger? logger = null, CancellationToken cancellationToken = default, Action<string>? progress = null)
    {
        var raw = Environment.GetEnvironmentVariable("PARITY_REPAIR_MAX_ROUNDS");
        var rounds = 2;
        if (!string.IsNullOrWhiteSpace(raw) && (!int.TryParse(raw, out rounds) || rounds < 0))
            throw new InvalidOperationException("PARITY_REPAIR_MAX_ROUNDS must be a non-negative integer.");
        var maxBatches = RepairBatchPlanner.MaxBatchesFromEnvironment();
        var attempts = 0;
        var accepted = 0;
        var batchCalls = 0;
        var tooLarge = new List<string>();
        // Why a batch's last answer was not kept, by gap, so the next round's batch for that gap is told.
        var batchNotes = new Dictionary<string, string>(StringComparer.Ordinal);
        string? note = null;
        var program = result.Program;

        // Same checks as a whole-program repair; null means the candidate was written and is now current.
        async Task<string?> AcceptAsync(IReadOnlyDictionary<string, string>? candidate)
        {
            if (candidate is null) return "Repair produced no usable candidate.";
            if (!current.Keys.ToHashSet(StringComparer.Ordinal).SetEquals(candidate.Keys)
                || candidate.Any(pair => string.IsNullOrWhiteSpace(pair.Value)
                    || (language.Equals("Java", StringComparison.OrdinalIgnoreCase)
                        ? JavaCompileGate.RejectCandidate(current[pair.Key], pair.Value, preserveAllTypes: true)
                        : CompileRepairAgent.Reject(current[pair.Key], pair.Value, new HashSet<string>())) is not null))
            {
                logger?.LogWarning("Repair rejected: file identities, public APIs or type declarations were lost. Program: {Program}", program);
                return "Repair rejected: file identities, public APIs or type declarations were lost.";
            }
            var measured = evaluate(candidate);
            if (measured.Outcome != ParityOutcome.Evaluated || measured.IsDiagnosticStub
                || measured.Score < result.Score
                || measured.Axes.Any(axis => result.Axes.Any(old =>
                    old.Name == axis.Name && axis.MatchedInCode < old.MatchedInCode))
                || !measured.Axes.Any(axis => result.Axes.Any(old =>
                    old.Name == axis.Name && axis.MatchedInCode > old.MatchedInCode)))
            {
                logger?.LogWarning("Repair rejected: revalidation found no code-coverage improvement or a regression. Program: {Program}", program);
                return "Repair rejected: revalidation found no code-coverage improvement or a regression.";
            }
            try
            {
                foreach (var pair in candidate) await File.WriteAllTextAsync(pair.Key, pair.Value, cancellationToken);
            }
            catch
            {
                foreach (var pair in current) await File.WriteAllTextAsync(pair.Key, pair.Value, CancellationToken.None);
                throw;
            }
            current = candidate.ToDictionary(pair => pair.Key, pair => pair.Value);
            result = measured;
            accepted++;
            return null;
        }

        // One round: the batches run in order on the current files, and each is kept or dropped on its own.
        async Task<string?> RunBatchesAsync(RepairBatchesRequiredException plan)
        {
            tooLarge.AddRange(plan.TooLarge.Except(tooLarge));
            var queue = plan.Batches.Select(keys => keys.ToList()).Take(maxBatches).ToList();
            var keptBefore = accepted;
            var lastProblem = (string?)null;
            for (var i = 0; i < queue.Count; i++)
            {
                cancellationToken.ThrowIfCancellationRequested();
                var open = result.Gaps.Select(ParityRepairFocus.GapKey).ToHashSet(StringComparer.Ordinal);
                var keys = queue[i].Where(open.Contains).ToList();
                if (keys.Count == 0) continue;
                var batch = new RepairBatch(i + 1, queue.Count, keys);
                progress?.Invoke(string.Create(CultureInfo.InvariantCulture,
                    $"Repairing {Path.GetFileName(program)} {batch.Label} ({keys.Count} gap(s))"));
                batchCalls++;
                IReadOnlyDictionary<string, string>? candidate;
                try
                {
                    candidate = await repair(new(program, language, source, current, result,
                        PreviousAttempt: keys.Select(key => batchNotes.GetValueOrDefault(key)).FirstOrDefault(n => n is not null),
                        Batch: batch)).WaitAsync(cancellationToken);
                }
                catch (RepairBatchesRequiredException split)
                {
                    // The batch was rejected as too large; its smaller parts take its place within the batch limit.
                    tooLarge.AddRange(split.TooLarge.Except(tooLarge));
                    var room = Math.Max(0, maxBatches - (queue.Count - 1));
                    queue.RemoveAt(i);
                    queue.InsertRange(i, split.Batches.Take(room).Select(part => part.ToList()));
                    i--;
                    continue;
                }
                catch (PromptTooLargeException ex)
                {
                    if (keys.Count == 1) tooLarge.Add(keys[0]);
                    else lastProblem = $"Batch stopped: {ex.Message}.";
                    logger?.LogWarning("Parity repair for {Program} {Batch} stopped: {Reason}.", program, batch.Label, ex.Message);
                    continue;
                }
                var problem = await AcceptAsync(candidate);
                foreach (var key in keys)
                    if (problem is null) batchNotes.Remove(key);
                    else batchNotes[key] = problem;
                if (problem is not null) lastProblem = problem;
                logger?.LogInformation("Parity repair for {Program} {Batch}: {Outcome}", program, batch.Label,
                    problem ?? string.Create(CultureInfo.InvariantCulture, $"kept, score now {result.Score:0.00}"));
            }
            var kept = accepted - keptBefore;
            return string.Create(CultureInfo.InvariantCulture,
                $"Repaired in batches because the prompt did not fit the model ({plan.Reason}): {kept} of {queue.Count} batch(es) kept.")
                + (lastProblem is null || kept == queue.Count ? "" : " Last problem: " + lastProblem);
        }

        while (attempts < rounds && Fails(result, threshold))
        {
            cancellationToken.ThrowIfCancellationRequested();
            attempts++;
            IReadOnlyDictionary<string, string>? candidate;
            var tooLargeSet = tooLarge.ToHashSet(StringComparer.Ordinal);
            var evidence = tooLarge.Count == 0 ? result
                : result with { Gaps = result.Gaps.Where(gap => !tooLargeSet.Contains(ParityRepairFocus.GapKey(gap))).ToList() };
            if (evidence.Gaps.Count == 0 && result.Gaps.Count > 0) break;
            try { candidate = await repair(new(program, language, source, current, evidence, PreviousAttempt: note)).WaitAsync(cancellationToken); }
            catch (RepairBatchesRequiredException plan)
            {
                note = await RunBatchesAsync(plan);
                continue;
            }
            catch (PromptTooLargeException ex)
            {
                // The next round would send the same prompt, so it would be rejected the same way.
                note = $"Repair stopped: {ex.Message}. The model did not run."
                    + (accepted == 0 ? " Original output retained." : "");
                logger?.LogWarning("Parity repair for {Program} stopped: {Reason}.", program, ex.Message);
                break;
            }
            catch (Exception ex) when (ex is not OperationCanceledException)
            {
                logger?.LogWarning(ex, "Parity repair failed for {Program}; retaining original output.", program);
                note = "Repair failed; original output retained.";
                break;
            }
            note = await AcceptAsync(candidate);
        }
        if (tooLarge.Count > 0)
            note = (note is null ? "" : note + " ") + $"Too large to repair even alone: {string.Join(", ", tooLarge)}.";
        return result with
        {
            RepairAttempts = attempts, AcceptedRepairs = accepted, RepairNote = note,
            RepairBatches = batchCalls, TooLargeToRepair = tooLarge,
        };
    }

    internal static ConversionParityReport BuildReport(
        List<ProgramParityResult> results, string targetLanguage, double threshold, ParityGate gate)
    {
        var evaluated = results.Where(r => r.Outcome == ParityOutcome.Evaluated && r.Score.HasValue).ToList();
        var stamped = results.Select(r => r with { Failed = Fails(r, threshold) }).ToList();

        return new ConversionParityReport
        {
            GeneratedAtUtc = DateTime.UtcNow,
            TargetLanguage = targetLanguage,
            Threshold = threshold,
            OnLowScore = gate == ParityGate.Stop ? "stop" : "warn",
            Programs = stamped,
            EvaluatedCount = evaluated.Count,
            NotEvaluatedCount = results.Count - evaluated.Count,
            BelowThresholdCount = stamped.Count(r => r.Failed),
            AverageScore = evaluated.Count == 0 ? null : Math.Round(evaluated.Average(r => r.Score!.Value), 4),
            ReducedEvidenceCount = evaluated.Count(r => r.EvidenceNotes.Any(n => !IsCarryNote(n))),
        };
    }

    private static bool HasCarryNote(ProgramParityResult result) =>
        result.EvidenceNotes.Any(IsCarryNote);

    private static string? ExtractCarryOrigin(ProgramParityResult cached)
    {
        var existing = cached.EvidenceNotes.FirstOrDefault(IsCarryNote);
        if (existing is null) return null;
        var origin = existing[CarryNotePrefix.Length..].TrimEnd('.');
        return string.IsNullOrWhiteSpace(origin) ? null : origin;
    }

    private static ProgramParityResult WithCarryNote(
        ProgramParityResult cached, string identity, string? explicitOrigin, string fromFolder)
    {
        var origin = !string.IsNullOrWhiteSpace(explicitOrigin)
            ? explicitOrigin
            : ExtractCarryOrigin(cached) ?? Path.GetFileName(Path.GetFullPath(fromFolder).TrimEnd('/', '\\'));
        var note = $"Carried unchanged from {origin}.";
        // Strip earlier carry notes so multi-hop carries never stack duplicate stamps.
        var notes = cached.EvidenceNotes
            .Where(n => !IsCarryNote(n))
            .Append(note)
            .Distinct(StringComparer.Ordinal)
            .ToArray();
        return cached with { Program = identity, EvidenceNotes = notes };
    }

    private static async Task<List<ProgramParityResult>> CollectCarriedResultsAsync(
        AssistedConversionPlan plan,
        string outputFolder,
        string sourceRoot,
        string factsDir,
        string targetLanguage,
        double threshold,
        StructuralContextProvider provider,
        StubCopybookCatalog stubCopybooks,
        HashSet<string> converted,
        Func<ParityRepairRequest, Task<IReadOnlyDictionary<string, string>?>>? repair,
        Func<string, string> Identity,
        ILogger? logger,
        CancellationToken cancellationToken)
    {
        var maps = new Dictionary<string, IReadOnlyList<GeneratedFileEntry>>(StringComparer.Ordinal);
        IReadOnlyList<GeneratedFileEntry> MapOf(string folder)
        {
            var key = Path.GetFullPath(folder);
            if (!maps.TryGetValue(key, out var entries))
                maps[key] = entries = GeneratedSourceMap.Read(key);
            return entries;
        }

        var reports = new Dictionary<string, ConversionParityReport?>(StringComparer.Ordinal);
        async ValueTask<ConversionParityReport?> ReportOfAsync(string folder)
        {
            var key = Path.GetFullPath(folder);
            if (reports.TryGetValue(key, out var existing)) return existing;
            var path = Path.Combine(key, ArtifactName);
            ConversionParityReport? parsed = null;
            if (File.Exists(path))
            {
                try
                {
                    parsed = JsonSerializer.Deserialize<ConversionParityReport>(
                        await File.ReadAllTextAsync(path, cancellationToken));
                }
                catch (Exception ex) when (ex is IOException or JsonException)
                {
                    logger?.LogWarning(ex, "[ConversionParity] Could not read prior parity artifact at {Path}; evaluating carried files from disk.", path);
                }
            }
            reports[key] = parsed;
            return parsed;
        }

        var outputMap = MapOf(outputFolder);

        async Task<bool> BoundCopybooksUnchangedAsync(CarriedProgram carried, string programIdentity)
        {
            var boundRefs = new List<string>();
            var evidence = DependencyEvidenceGate.LoadEvidence(factsDir, programIdentity, sourceRoot)
                ?? DependencyEvidenceGate.LoadEvidence(factsDir, carried.Program, sourceRoot);
            if (evidence is not null)
            {
                foreach (var def in evidence.Definitions.Where(d => d.Kind == "COPY"))
                {
                    if (!string.IsNullOrWhiteSpace(def.Path)) boundRefs.Add(Identity(def.Path));
                    else if (!string.IsNullOrWhiteSpace(def.Name)) boundRefs.Add(def.Name);
                }
            }
            else
            {
                foreach (var cb in ProgramFactsArtifactLocator.TryLoad(factsDir, programIdentity)?.Data.CopybooksUsed ?? [])
                {
                    if (!string.IsNullOrWhiteSpace(cb)) boundRefs.Add(cb);
                }
                var srcPath = Path.GetFullPath(Path.Combine(sourceRoot, SourcePathHelper.ToOsRelativePath(programIdentity)));
                if (File.Exists(srcPath))
                {
                    foreach (var target in Helpers.ProgramSelection.CopyTargets(await File.ReadAllTextAsync(srcPath, cancellationToken)))
                        boundRefs.Add(target);
                }
            }

            if (boundRefs.Count == 0) return true;

            bool MatchesBound(string mapSource, string bound)
            {
                var rel = Identity(mapSource);
                if (bound.Contains('/') || bound.Contains('\\'))
                    return string.Equals(rel, SourcePathHelper.NormalizeRelativePath(bound), StringComparison.OrdinalIgnoreCase);
                if (bound.Contains('.'))
                    return string.Equals(rel, bound, StringComparison.OrdinalIgnoreCase)
                        || string.Equals(Path.GetFileName(rel), bound, StringComparison.OrdinalIgnoreCase);
                return string.Equals(Path.GetFileNameWithoutExtension(rel), bound, StringComparison.OrdinalIgnoreCase);
            }

            var fromCopybooks = MapOf(carried.From)
                .Where(e => e.Kind == "copybook" && boundRefs.Any(b => MatchesBound(e.Source, b)))
                .Select(e => e.Generated.Replace('\\', '/'))
                .ToHashSet(StringComparer.Ordinal);
            var outCopybooks = outputMap
                .Where(e => e.Kind == "copybook" && boundRefs.Any(b => MatchesBound(e.Source, b)))
                .Select(e => e.Generated.Replace('\\', '/'))
                .ToHashSet(StringComparer.Ordinal);

            if (!fromCopybooks.SetEquals(outCopybooks)) return false;
            return outCopybooks.All(rel =>
                !AssistedConversionScope.IsMutatedCarriedFile(rel)
                && AssistedIncremental.SameBytes(carried.From, outputFolder, rel));
        }

        async Task<ProgramParityResult> EvaluateCarriedOnDiskAsync(
            string identity, IReadOnlyList<string> fullPaths, bool allowRepair)
        {
            var existingPaths = fullPaths.Where(File.Exists).Distinct(StringComparer.Ordinal).ToList();
            if (existingPaths.Count == 0)
                return NoOutput(identity, 1);

            var names = existingPaths.Select(Path.GetFileName).OrderBy(n => n, StringComparer.Ordinal).ToList();
            var generatedFile = names.Count == 1 ? names[0]! : $"{names[0]} (+{names.Count - 1} more)";
            var parts = new List<string>();
            var current = new Dictionary<string, string>(StringComparer.Ordinal);
            var readFailures = new List<string>();
            foreach (var path in existingPaths)
            {
                try
                {
                    var text = await File.ReadAllTextAsync(path, cancellationToken);
                    parts.Add(text);
                    current[path] = text;
                }
                catch (Exception ex) when (ex is not OperationCanceledException)
                {
                    readFailures.Add($"{Path.GetFileName(path)} ({ex.GetType().Name})");
                }
            }

            if (parts.Count == 0)
            {
                return new ProgramParityResult
                {
                    Program = identity,
                    GeneratedFile = generatedFile,
                    Outcome = ParityOutcome.NotEvaluated,
                    NotEvaluatedReason = $"Generated output on disk could not be read: {string.Join(", ", readFailures)}.",
                };
            }

            StructuralContext? context = null;
            try
            {
                context = await provider.GetAsync(identity);
            }
            catch (Exception ex)
            {
                logger?.LogWarning(ex, "[ConversionParity] StructuralContext lookup failed for carried {Program}", identity);
            }

            var facts = ProgramFactsArtifactLocator.TryLoad(factsDir, identity);
            var measured = ConversionParityValidator.Evaluate(
                identity, generatedFile, string.Join("\n", parts), context, facts, stubCopybooks);
            if (readFailures.Count > 0)
            {
                measured = new ProgramParityResult
                {
                    Program = identity,
                    GeneratedFile = generatedFile,
                    Outcome = ParityOutcome.NotEvaluated,
                    NotEvaluatedReason = $"Partial generated output: could not read {string.Join(", ", readFailures)}.",
                };
            }
            else if (allowRepair && repair is not null && Fails(measured, threshold))
            {
                var sourcePath = Path.GetFullPath(Path.Combine(sourceRoot, SourcePathHelper.ToOsRelativePath(identity)));
                if (File.Exists(sourcePath))
                {
                    measured = await RepairAsync(
                        measured,
                        await File.ReadAllTextAsync(sourcePath, cancellationToken),
                        current,
                        targetLanguage,
                        threshold,
                        repair,
                        candidate => ConversionParityValidator.Evaluate(
                            identity, generatedFile, string.Join("\n", candidate.Values), context, facts, stubCopybooks),
                        logger,
                        cancellationToken);
                }
            }

            return measured;
        }

        var carriedResults = new List<ProgramParityResult>();

        foreach (var carried in plan.Carried)
        {
            var program = Identity(carried.Program);
            if (!converted.Add(program)) continue;

            var ownOut = outputMap
                .Where(e => e.Kind == "program" && AssistedIncremental.SameSource(Identity(e.Source), program))
                .ToList();
            if (ownOut.Count == 0)
            {
                ownOut = plan.CarriedFiles
                    .Where(e => e.Kind == "program" && AssistedIncremental.SameSource(Identity(e.Source), program))
                    .ToList();
            }

            var ownFrom = MapOf(carried.From)
                .Where(e => e.Kind == "program" && AssistedIncremental.SameSource(Identity(e.Source), program))
                .ToList();
            if (ownFrom.Count == 0) ownFrom = ownOut;

            var outRels = ownOut.Select(e => e.Generated.Replace('\\', '/')).ToHashSet(StringComparer.Ordinal);
            var fromRels = ownFrom.Select(e => e.Generated.Replace('\\', '/')).ToHashSet(StringComparer.Ordinal);
            var ownUnchanged = outRels.Count > 0
                && outRels.SetEquals(fromRels)
                && outRels.All(rel =>
                    !AssistedConversionScope.IsMutatedCarriedFile(rel)
                    && AssistedIncremental.SameBytes(carried.From, outputFolder, rel));
            var copybooksUnchanged = ownUnchanged && await BoundCopybooksUnchangedAsync(carried, program);

            if (ownUnchanged && copybooksUnchanged)
            {
                var priorReport = await ReportOfAsync(carried.From);
                var cached = priorReport?.Programs.FirstOrDefault(p =>
                    AssistedIncremental.SameSource(Identity(p.Program), program)
                    || AssistedIncremental.SameSource(p.Program, carried.Program));
                if (cached is { Outcome: ParityOutcome.Evaluated })
                {
                    carriedResults.Add(WithCarryNote(cached, program, carried.ConvertedIn, carried.From));
                    continue;
                }
            }

            var fullPaths = ownOut
                .Select(e => AssistedIncremental.Inside(outputFolder, e.Generated))
                .Where(p => p is not null)
                .Select(p => p!)
                .ToList();
            carriedResults.Add(await EvaluateCarriedOnDiskAsync(program, fullPaths, allowRepair: !ownUnchanged));
        }

        foreach (var cbGroup in plan.CarriedFiles
            .Where(e => e.Kind == "copybook")
            .GroupBy(e => Identity(e.Source), StringComparer.OrdinalIgnoreCase))
        {
            var copybook = cbGroup.Key;
            if (string.IsNullOrWhiteSpace(copybook) || !converted.Add(copybook)) continue;

            var fromFolder = cbGroup
                .Select(e => AssistedIncremental.ResolveOriginFolder(plan, e))
                .FirstOrDefault(f => !string.IsNullOrWhiteSpace(f));
            var entries = outputMap
                .Where(e => e.Kind == "copybook" && AssistedIncremental.SameSource(Identity(e.Source), copybook))
                .ToList();
            if (entries.Count == 0) entries = cbGroup.ToList();

            var outRels = entries.Select(e => e.Generated.Replace('\\', '/')).ToHashSet(StringComparer.Ordinal);
            var ownUnchanged = !string.IsNullOrWhiteSpace(fromFolder)
                && outRels.Count > 0
                && outRels.All(rel =>
                    !AssistedConversionScope.IsMutatedCarriedFile(rel)
                    && AssistedIncremental.SameBytes(fromFolder!, outputFolder, rel));

            if (ownUnchanged)
            {
                var priorReport = await ReportOfAsync(fromFolder!);
                var cached = priorReport?.Programs.FirstOrDefault(p =>
                    AssistedIncremental.SameSource(Identity(p.Program), copybook)
                    || AssistedIncremental.SameSource(p.Program, cbGroup.First().Source));
                if (cached is { Outcome: ParityOutcome.Evaluated })
                {
                    var explicitOrigin = ExtractCarryOrigin(cached)
                        ?? cbGroup.Select(e => e.ConvertedIn).FirstOrDefault(c => !string.IsNullOrWhiteSpace(c));
                    carriedResults.Add(WithCarryNote(cached, copybook, explicitOrigin, fromFolder!));
                    continue;
                }
            }

            var fullPaths = entries
                .Select(e => AssistedIncremental.Inside(outputFolder, e.Generated))
                .Where(p => p is not null)
                .Select(p => p!)
                .ToList();
            carriedResults.Add(await EvaluateCarriedOnDiskAsync(copybook, fullPaths, allowRepair: !ownUnchanged));
        }

        return carriedResults;
    }

    private static async Task WriteArtifactAsync(
        ConversionParityReport report, string outputFolder, ILogger? logger)
    {
        try
        {
            Directory.CreateDirectory(outputFolder);
            var path = Path.Join(outputFolder, ArtifactName);
            var json = JsonSerializer.Serialize(report, new JsonSerializerOptions { WriteIndented = true });
            await File.WriteAllTextAsync(path, json);
            logger?.LogInformation("[ConversionParity] Wrote {Path}", path);
        }
        catch (Exception ex)
        {
            logger?.LogError(ex, "[ConversionParity] Could not persist {Artifact}; validation cannot be accepted.", ArtifactName);
            throw;
        }
    }

    internal static string BuildMarkdown(ConversionParityReport report)
    {
        var sb = new StringBuilder();
        sb.AppendLine("## 🔍 Conversion Parity (preview)");
        sb.AppendLine();
        var attemptedRepairs = report.Programs.Where(program => program.RepairAttempts > 0).ToList();
        if (attemptedRepairs.Count > 0)
        {
            sb.AppendLine("### Bounded parity repairs");
            sb.AppendLine();
            sb.AppendLine("| Source | Attempts | Batches | Accepted | Remaining issue |");
            sb.AppendLine("|---|---|---|---|---|");
            foreach (var program in attemptedRepairs)
                sb.AppendLine($"| {program.Program} | {program.RepairAttempts} | {(program.RepairBatches == 0 ? "-" : program.RepairBatches.ToString(CultureInfo.InvariantCulture))} | {program.AcceptedRepairs} | {program.RepairNote ?? (program.Failed ? "Parity gaps remain." : "-")} |");
            sb.AppendLine();
        }

        if (report.EvaluatedCount == 0)
        {
            sb.AppendLine($"**No program could be evaluated** ({report.NotEvaluatedCount} skipped). Parity needs structural context — run `./doctor.sh rekt-full` before converting.");
            sb.AppendLine();
            AppendNotEvaluated(sb, report);
            return sb.ToString();
        }

        // MIN_PROGRAM_SCORE is parsed invariantly, so the value shown must round-trip under any locale.
        sb.AppendLine(FormattableString.Invariant(
            $"Structural coverage of the generated {report.TargetLanguage} against the COBOL each file came from. Threshold `MIN_PROGRAM_SCORE={report.Threshold:0.##}`, gate `ON_LOW_SCORE={report.OnLowScore}`."));
        sb.AppendLine();
        sb.AppendLine($"- Evaluated: **{report.EvaluatedCount}**, not evaluated: **{report.NotEvaluatedCount}**");
        sb.AppendLine(FormattableString.Invariant($"- Average score: **{report.AverageScore:0.00}**"));
        if (report.ReducedEvidenceCount > 0)
        {
            sb.AppendLine(FormattableString.Invariant(
                $"- Scored against reduced evidence: **{report.ReducedEvidenceCount}** of {report.EvaluatedCount}"));
            sb.AppendLine("  (see each program's evidence notes: unavailable copybook fields are excluded, "
                + "and directly declared copybook members do not establish nested COPY or storage-layout equivalence)");
        }
        sb.AppendLine($"- Failing parity: **{report.BelowThresholdCount}**");
        sb.AppendLine();

        var flagged = report.Programs
            .Where(p => Fails(p, report.Threshold))
            .OrderBy(p => p.Score ?? 0)
            .ToList();

        if (flagged.Count > 0)
        {
            sb.AppendLine("### Programs failing parity");
            sb.AppendLine();
            sb.AppendLine("| COBOL Source | Generated File | Score | Missing | Lost axes |");
            sb.AppendLine("|---|---|---|---|---|");
            foreach (var p in flagged.Take(20))
            {
                var missing = p.Gaps.Count(g => g.Kind == ParityGapKind.Missing);
                var lost = p.LostAxes.Count == 0 ? "-" : string.Join(", ", p.LostAxes);
                sb.AppendLine(FormattableString.Invariant(
                    $"| {p.Program} | {Path.GetFileName(p.GeneratedFile ?? "-")} | {p.Score:0.00} | {missing} | {lost} |"));
            }
            sb.AppendLine();

            foreach (var p in flagged.Take(5))
            {
                var missing = p.Gaps.Where(g => g.Kind == ParityGapKind.Missing).Take(12).ToList();
                if (missing.Count == 0) continue;
                sb.AppendLine($"**{p.Program}** — not represented in the generated code:");
                sb.AppendLine();
                foreach (var g in missing)
                {
                    var detail = string.IsNullOrWhiteSpace(g.Detail) ? string.Empty : $" — {g.Detail}";
                    sb.AppendLine($"- `{g.Axis}`: `{g.Symbol}`{detail}");
                }
                sb.AppendLine();
            }
        }
        else
        {
            sb.AppendLine("All evaluated programs meet the threshold.");
            sb.AppendLine();
        }

        AppendNotEvaluated(sb, report);

        sb.AppendLine("Parity measures structural representation, not behavioural equivalence. A passing score means the COBOL procedures, fields, `CALL` targets and SQL tables are visible in the generated code — it does not mean the logic is correct.");
        sb.AppendLine();
        return sb.ToString();
    }

    private static void AppendNotEvaluated(StringBuilder sb, ConversionParityReport report)
    {
        var skipped = report.Programs.Where(p => p.Outcome == ParityOutcome.NotEvaluated).ToList();
        if (skipped.Count == 0) return;

        sb.AppendLine("### Not evaluated");
        sb.AppendLine();
        sb.AppendLine("These programs have **no parity result** — absence of a gap here is not evidence of a good conversion.");
        sb.AppendLine();
        sb.AppendLine("| COBOL Source | Reason |");
        sb.AppendLine("|---|---|");
        foreach (var p in skipped.Take(20))
        {
            sb.AppendLine($"| {p.Program} | {p.NotEvaluatedReason} |");
        }
        sb.AppendLine();
    }

    private static ProgramParityResult NotEvaluated(string program, string? generatedFile, string reason) => new()
    {
        Program = program,
        GeneratedFile = generatedFile,
        Outcome = ParityOutcome.NotEvaluated,
        NotEvaluatedReason = reason,
    };

    private static ProgramParityResult NoOutput(string program, int sharingCount = 1) => new()
    {
        Program = program,
        Outcome = ParityOutcome.Evaluated,
        Score = 0,
        Gaps = [new ParityGap
        {
            Axis = "file",
            Symbol = program,
            Kind = ParityGapKind.Missing,
            Detail = sharingCount > 1
                ? $"Conversion produced no output file for any of the {sharingCount} source " +
                  $"programs named '{program}'."
                : "Conversion produced no output file for this source program.",
        }],
    };

    // A program fails parity if its weighted score is short, or if any axis that had expected
    // symbols has none of them in code. Renormalisation can otherwise keep a whole-axis loss
    // above the threshold: dropping every CALL target scores 0.76 against a 0.75 gate.
    internal static bool Fails(ProgramParityResult result, double threshold) =>
        result.Outcome == ParityOutcome.Evaluated
        && (result.Score is { } score && score < threshold || result.LostAxes.Count > 0);

    internal static double ReadThreshold(ILogger? logger = null)
    {
        var raw = Environment.GetEnvironmentVariable("MIN_PROGRAM_SCORE");
        if (string.IsNullOrWhiteSpace(raw)) return DefaultThreshold;

        if (!double.TryParse(raw, System.Globalization.NumberStyles.Float,
                System.Globalization.CultureInfo.InvariantCulture, out var value)
            || !double.IsFinite(value))
        {
            logger?.LogWarning(
                "[ConversionParity] MIN_PROGRAM_SCORE='{Raw}' is not a finite number; using {Default}.", raw, DefaultThreshold);
            return DefaultThreshold;
        }

        return Math.Clamp(value, 0.0, 1.0);
    }

    internal static int ReadMaxParallelRepairs(ILogger? logger = null)
    {
        var raw = Environment.GetEnvironmentVariable(MaxParallelRepairsVariable);
        if (string.IsNullOrWhiteSpace(raw)) return DefaultMaxParallelRepairs;
        if (int.TryParse(raw, NumberStyles.Integer, CultureInfo.InvariantCulture, out var value) && value >= 1)
            return value;
        logger?.LogWarning("[ConversionParity] {Variable}='{Raw}' is not a positive integer; using {Default}.",
            MaxParallelRepairsVariable, raw, DefaultMaxParallelRepairs);
        return DefaultMaxParallelRepairs;
    }

    internal static ParityGate ReadGate(ILogger? logger = null)
    {
        var raw = Environment.GetEnvironmentVariable("ON_LOW_SCORE");
        if (string.IsNullOrWhiteSpace(raw)) return ParityGate.Warn;

        if (string.Equals(raw, "stop", StringComparison.OrdinalIgnoreCase)) return ParityGate.Stop;
        if (string.Equals(raw, "warn", StringComparison.OrdinalIgnoreCase)) return ParityGate.Warn;

        logger?.LogWarning("[ConversionParity] ON_LOW_SCORE='{Raw}' is not 'warn' or 'stop'; using 'warn'.", raw);
        return ParityGate.Warn;
    }

    internal enum ParityGate
    {
        Warn,
        Stop,
    }
}

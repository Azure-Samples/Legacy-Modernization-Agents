using System.Diagnostics;
using System.Globalization;
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using CobolToQuarkusMigration.Agents;
using CobolToQuarkusMigration.Agents.Infrastructure;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Agents.Interfaces;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using CobolToQuarkusMigration.Jcl;
using CobolToQuarkusMigration.Models;

namespace CobolToQuarkusMigration.Helpers;

public sealed record ParserFact(string Kind, string Name, string Detail, string Source);

public sealed class ParserProgram
{
    public required string Identity { get; init; }
    public required string FilePath { get; init; }
    public string Name => Path.GetFileName(Identity);
    // verified, not verified, stale or not parsed.
    public required string Evidence { get; init; }
    public required string ReadStatus { get; init; }
    public List<ParserFact> Calls { get; } = [];
    public List<ParserFact> Copybooks { get; } = [];
    public List<ParserFact> Data { get; } = [];
    public List<ParserFact> Screens { get; } = [];
    public List<ParserFact> Transactions { get; } = [];
    public List<ParserFact> Contracts { get; } = [];
    public List<string> Gaps { get; } = [];
    public bool Verified => Evidence == ParserFactsReport.Verified;
}

public sealed record ParserJob(string Name, string File, IReadOnlyList<string> Steps);

public sealed class ParserFactsSnapshot
{
    public string SourceRoot { get; init; } = "";
    public List<ParserProgram> Programs { get; init; } = [];
    public List<ParserJob> Jobs { get; init; } = [];
    public List<string> Notes { get; } = [];
    // Dependency edges, copybook usage and runtime facts of the verified programs only.
    public DependencyMap Map { get; init; } = new();
    public bool Available => Programs.Any(p => p.Evidence is ParserFactsReport.Verified or ParserFactsReport.NotVerified);

    public ParserProgram? For(string filePath)
    {
        if (string.IsNullOrWhiteSpace(filePath)) return null;
        var full = Path.GetFullPath(filePath);
        return Programs.FirstOrDefault(p => SamePath(p.FilePath, full))
            ?? (File.Exists(full) ? Programs.FirstOrDefault(p => SamePath(p.FilePath, PyCompat.Resolve(full))) : null);
    }

    private static bool SamePath(string left, string right) => string.Equals(left, right,
        OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal);
}

// Turns Starforge parser evidence (output/rekt) into reverse-engineering report sections and prompt facts.
// Reads only what the conversion gate reads; never invents facts when evidence is missing.
public static class ParserFactsReport
{
    public const string Verified = "verified";
    public const string NotVerified = "not verified";
    public const string Stale = "stale";
    public const string NotParsed = "not parsed";
    public const string ParserSource = "parser";
    public const string PartialSource = "parser (partial)";
    public const string AiSource = "AI-inferred";
    public const string StepSwitch = "RE_PARSER_STEP";
    internal const int PromptBudget = 1500;
    private const int PromptListLimit = 12;
    private static readonly TimeSpan ParseTimeout = TimeSpan.FromMinutes(60);

    public delegate Task<string?> ParseRunner(string repoRoot, IReadOnlyList<string> programs, CancellationToken cancellationToken);

    // The reverse-engineering "Parser Facts" step: read or refresh evidence and hand per-program facts to the extractor.
    public static async Task<ParserFactsSnapshot> RunStepAsync(string sourceFolder, IReadOnlyList<CobolFile> files,
        EnhancedLogger logger, BusinessLogicExtractorAgent? extractor, CancellationToken cancellationToken)
    {
        var snapshot = await PrepareAsync(sourceFolder, files, cancellationToken: cancellationToken);
        foreach (var note in snapshot.Notes) Console.WriteLine("ℹ️  " + note);
        if (snapshot.Available)
        {
            logger.ShowSuccess(string.Format(CultureInfo.InvariantCulture, "Parser facts: {0} of {1} program(s) verified",
                snapshot.Programs.Count(p => p.Verified), snapshot.Programs.Count));
        }
        else
        {
            var reason = snapshot.Notes.LastOrDefault() ?? "no parser evidence";
            logger.ShowWarning($"Parser facts unavailable ({reason.TrimEnd('.')}); continuing with AI-only analysis.");
            AiLoopEvents.Fallback("StarforgeParser", "reverse-engineering", "parser facts unavailable", reason);
        }
        if (extractor is not null) extractor.ParserFactsProvider = file => PromptBlock(snapshot.For(file.FilePath));
        return snapshot;
    }

    // The mapper accepts only a fully verified set; when it refuses, keep the verified parser edges and mark the rest AI-inferred.
    public static async Task<DependencyMap> MapDependenciesAsync(IDependencyMapperAgent mapper, ParserFactsSnapshot snapshot,
        List<CobolFile> files, List<CobolAnalysis> analyses, EnhancedLogger logger)
    {
        if (mapper is AgentBase agent) agent.SourceDirectory = snapshot.SourceRoot;
        try
        {
            return await mapper.AnalyzeDependenciesAsync(files, analyses);
        }
        catch (InvalidDataException ex)
        {
            logger.ShowWarning("Not every file passed the parser dependency check; using verified parser edges and marking the rest AI-inferred.");
            AiLoopEvents.Fallback("DependencyMapperAgent", "reverse-engineering", "parser evidence incomplete", null);
            var map = FallbackDependencyMap(snapshot, analyses, ex.Message);
            map.MermaidDiagram = await mapper.GenerateMermaidDiagramAsync(map) ?? "";
            return map;
        }
    }

    // Reuses current evidence; parses programs whose evidence is missing or older than the source, then reads again.
    public static async Task<ParserFactsSnapshot> PrepareAsync(
        string sourceFolder, IReadOnlyList<CobolFile> files, string? repoRoot = null,
        ParseRunner? runParse = null, CancellationToken cancellationToken = default)
    {
        repoRoot ??= RepositoryRootLocator.Find();
        if (repoRoot is null)
        {
            var empty = Load(sourceFolder, files, factsDirectory: null);
            empty.Notes.Add("No repository root found, so parser evidence could not be read.");
            return empty;
        }
        var factsDirectory = ConversionEligibility.FactsDirectory(repoRoot);
        var snapshot = Load(sourceFolder, files, factsDirectory);
        var needed = snapshot.Programs.Where(p => p.Evidence is Stale or NotParsed).ToList();
        if (needed.Count == 0) return snapshot;

        var parseRoot = Path.Join(repoRoot, "source");
        var blocker = ParseBlocker(repoRoot, parseRoot, needed, runParse is null);
        if (blocker is not null)
        {
            snapshot.Notes.Add($"Parser step skipped: {blocker}.");
            return snapshot;
        }

        var filter = needed.Select(p => SourcePathHelper.NormalizeRelativePath(
            Path.GetRelativePath(PyCompat.Resolve(parseRoot), PyCompat.Resolve(p.FilePath)))).ToList();
        AiLoopEvents.SubStageStarted("Starforge parse");
        Console.WriteLine(string.Format(CultureInfo.InvariantCulture,
            "🔎 Parsing {0} program(s) with Starforge (missing or out-of-date parser evidence)...", filter.Count));
        string? failure;
        try
        {
            failure = await (runParse ?? RunDoctorParseAsync)(repoRoot, filter, cancellationToken);
        }
        catch (Exception ex) when (ex is IOException or InvalidOperationException or System.ComponentModel.Win32Exception)
        {
            failure = ex.Message;
        }
        var reloaded = Load(sourceFolder, files, factsDirectory);
        reloaded.Notes.Add(failure is null
            ? string.Format(CultureInfo.InvariantCulture, "Starforge parsed {0} program(s) for this run.", filter.Count)
            : $"Starforge parse failed: {failure}.");
        return reloaded;
    }

    private static string? ParseBlocker(string repoRoot, string parseRoot, IReadOnlyList<ParserProgram> needed, bool defaultRunner)
    {
        if (string.Equals(Environment.GetEnvironmentVariable(StepSwitch), "off", StringComparison.OrdinalIgnoreCase))
            return $"{StepSwitch}=off";
        if (defaultRunner && !File.Exists(Path.Join(repoRoot, RepositoryRootLocator.Marker)))
            return "doctor.sh was not found in the repository root";
        if (!Directory.Exists(parseRoot)) return "the repository has no source/ folder";
        var root = PyCompat.Resolve(parseRoot);
        var outside = needed.FirstOrDefault(p => !IsUnder(PyCompat.Resolve(p.FilePath), root));
        return outside is null ? null
            : $"{outside.Name} is not under source/, which is the folder the parser reads; run ./doctor.sh rekt-parse with the estate in source/";
    }

    // Runs the same parse as ./doctor.sh rekt-parse, limited to the programs that need it.
    internal static async Task<string?> RunDoctorParseAsync(string repoRoot, IReadOnlyList<string> programs, CancellationToken cancellationToken)
    {
        var info = new ProcessStartInfo("bash")
        {
            WorkingDirectory = repoRoot,
            RedirectStandardInput = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            UseShellExecute = false,
        };
        info.ArgumentList.Add(Path.Join(repoRoot, RepositoryRootLocator.Marker));
        info.ArgumentList.Add("rekt-parse");
        info.Environment["_REKT_PROGRAM_FILTER"] = string.Join(",", programs);
        // The parse always reads source/; a run-level COBOL_SOURCE_FOLDER naming one estate would make doctor.sh refuse.
        info.Environment["COBOL_SOURCE_FOLDER"] = "source";
        // Teaching would call the user's AI endpoint; this parse only refreshes evidence, so it never teaches.
        info.Environment["STARFORGE_TEACH"] = "off";
        var self = typeof(ParserFactsReport).Assembly.Location;
        if (string.IsNullOrEmpty(Environment.GetEnvironmentVariable("MIGRATION_CLI_ASSEMBLY")) && File.Exists(self))
            info.Environment["MIGRATION_CLI_ASSEMBLY"] = self;
        var starforge = Path.Join(AppContext.BaseDirectory, "starforge.dll");
        if (string.IsNullOrEmpty(Environment.GetEnvironmentVariable("STARFORGE_CLI_ASSEMBLY")) && File.Exists(starforge))
            info.Environment["STARFORGE_CLI_ASSEMBLY"] = starforge;

        using var process = new Process { StartInfo = info };
        process.OutputDataReceived += (_, e) => { if (e.Data is not null) Console.WriteLine("  " + e.Data); };
        process.ErrorDataReceived += (_, e) => { if (e.Data is not null) Console.Error.WriteLine("  " + e.Data); };
        process.Start();
        process.StandardInput.Close();
        process.BeginOutputReadLine();
        process.BeginErrorReadLine();
        using var timeout = CancellationTokenSource.CreateLinkedTokenSource(cancellationToken);
        timeout.CancelAfter(ParseTimeout);
        try
        {
            await process.WaitForExitAsync(timeout.Token);
        }
        catch (OperationCanceledException)
        {
            try { process.Kill(entireProcessTree: true); }
            catch (InvalidOperationException) { }
            cancellationToken.ThrowIfCancellationRequested();
            return string.Format(CultureInfo.InvariantCulture, "the parse did not finish within {0} minutes", ParseTimeout.TotalMinutes);
        }
        return process.ExitCode == 0 ? null
            : string.Format(CultureInfo.InvariantCulture, "./doctor.sh rekt-parse exited with code {0}", process.ExitCode);
    }

    public static ParserFactsSnapshot Load(string sourceFolder, IReadOnlyList<CobolFile> files, string? factsDirectory)
    {
        var scope = factsDirectory is null
            ? new EstateEvidenceScope(sourceFolder, [], null)
            : EstateEvidenceScope.Resolve(sourceFolder, factsDirectory, null);
        var root = scope.Widened ? scope.SourceRoot : Path.GetFullPath(sourceFolder);
        var programs = new List<ParserProgram>();
        var map = new DependencyMap();
        var gate = factsDirectory is null ? null : new DependencyEvidenceGate(factsDirectory);
        var catalog = new Lazy<ProgramSourceCatalog>(() => ProgramSourceCatalog.FromStagingDirectory(root));
        // One shared walk of the facts folder; the locator's own fallback would walk it once per unparsed program.
        var listing = new Lazy<IReadOnlyCollection<string>>(() => factsDirectory is not null && Directory.Exists(factsDirectory)
            ? Directory.EnumerateFiles(factsDirectory, "*" + ProgramFactsArtifactLocator.FactsSuffix, SearchOption.AllDirectories).ToArray()
            : []);
        foreach (var file in files.Where(f => SourceTypeRegistry.IsCobolProgram(f.FileName)))
        {
            var path = Path.GetFullPath(file.FilePath);
            // The parse records real paths (macOS /tmp is /private/tmp); the widened root is a real path.
            if (!IsUnder(path, root) && File.Exists(path)) path = PyCompat.Resolve(path);
            if (!IsUnder(path, root)) continue;
            var probe = new CobolFile { FileName = file.FileName, FilePath = path, Content = "" };
            var identity = DependencyEvidenceGate.Identity(probe, root);
            programs.Add(ReadProgram(probe, identity, root, factsDirectory, gate, catalog, listing, map));
        }
        return new ParserFactsSnapshot
        {
            SourceRoot = root,
            Programs = programs,
            Jobs = factsDirectory is null ? [] : ReadJobs(sourceFolder, root, factsDirectory),
            Map = map,
        };
    }

    private static ParserProgram ReadProgram(CobolFile probe, string identity, string root, string? factsDirectory,
        DependencyEvidenceGate? gate, Lazy<ProgramSourceCatalog> catalog, Lazy<IReadOnlyCollection<string>> listing, DependencyMap combined)
    {
        DependencyEvidence? evidence = null;
        ProgramFacts? facts = null;
        if (factsDirectory is not null)
        {
            try { evidence = DependencyEvidenceGate.LoadEvidence(factsDirectory, identity, root); }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException) { }
            facts = ProgramFactsArtifactLocator.TryLoad(factsDirectory, identity, () => listing.Value);
        }
        var recorded = evidence?.OriginalSourceSha256 is { Length: > 0 } sha ? sha : facts?.DependencyEvidence?.OriginalSourceSha256;
        string status;
        if (evidence is null && facts is null) status = NotParsed;
        else if (string.IsNullOrEmpty(recorded) || !string.Equals(recorded, Sha256(probe.FilePath), StringComparison.OrdinalIgnoreCase))
            status = Stale;
        else status = NotVerified;

        DependencyMap? verified = null;
        var issues = new List<string>();
        if (status == NotVerified && gate is not null)
        {
            try
            {
                verified = gate.RequireVerified([probe], root, null, catalog.Value);
                status = Verified;
            }
            catch (InvalidDataException ex)
            {
                issues.AddRange(ex.Message.Split("\n- ", StringSplitOptions.RemoveEmptyEntries).Skip(1));
            }
        }

        var program = new ParserProgram
        {
            Identity = identity,
            FilePath = probe.FilePath,
            Evidence = status,
            ReadStatus = facts?.Confidence switch
            {
                FactConfidence.High => "Full",
                FactConfidence.Partial => "Partial",
                FactConfidence.Low => "Low",
                _ => status == Verified ? "Not recorded" : "Not read",
            },
        };
        if (verified is not null)
        {
            AddVerifiedFacts(program, verified);
            combined.Dependencies.AddRange(verified.Dependencies);
            foreach (var (key, value) in verified.CopybookUsage) combined.CopybookUsage[key] = value;
            combined.RuntimeRequirements.AddRange(verified.RuntimeRequirements.Where(r => r.Program == identity));
        }
        else if (facts is not null && status == NotVerified)
        {
            // Current but incomplete evidence still names what the parser did read.
            program.Copybooks.AddRange(facts.Data.CopybooksUsed.Distinct(StringComparer.OrdinalIgnoreCase)
                .Select(name => new ParserFact("Copybook", Stem(name), "", PartialSource)));
            program.Calls.AddRange(facts.Callees.Distinct(StringComparer.OrdinalIgnoreCase)
                .Select(name => new ParserFact("CALL", Stem(name), "", PartialSource)));
        }

        switch (status)
        {
            case NotParsed: program.Gaps.Add("No parser evidence; run ./doctor.sh rekt-parse."); break;
            case Stale: program.Gaps.Add("Source changed since the last parse; parser evidence is out of date."); break;
        }
        if (program.ReadStatus is "Partial" or "Low")
            program.Gaps.Add($"Parser read status is {program.ReadStatus}; some code was not read.");
        foreach (var warning in facts?.Warnings ?? [])
        {
            if (warning.StartsWith("missing-copybook:", StringComparison.OrdinalIgnoreCase))
                program.Gaps.Add($"Missing copybook {warning["missing-copybook:".Length..]}.");
            else if (warning.StartsWith("taught-statement:", StringComparison.Ordinal))
                program.Gaps.Add($"Taught statement (effects unknown): {warning["taught-statement:".Length..]}.");
            else if (warning.StartsWith("taught-exec:", StringComparison.Ordinal))
                program.Gaps.Add($"Taught EXEC (effects unknown): {warning["taught-exec:".Length..]}.");
            else if (warning.StartsWith("parser-warning:", StringComparison.Ordinal))
                program.Gaps.Add($"Parser warning: {warning["parser-warning:".Length..]}.");
        }
        foreach (var issue in issues.Take(3))
            program.Gaps.Add(Shorten(issue.StartsWith(identity + ": ", StringComparison.Ordinal) ? issue[(identity.Length + 2)..] : issue));
        if (issues.Count > 3)
            program.Gaps.Add(string.Format(CultureInfo.InvariantCulture, "{0} more evidence issue(s).", issues.Count - 3));
        return program;
    }

    private static void AddVerifiedFacts(ParserProgram program, DependencyMap map)
    {
        var requirements = map.RuntimeRequirements.Where(r => r.Program == program.Identity).ToList();
        var transfers = new List<(string Kind, string Target)>();
        var data = new Dictionary<(string Kind, string Name, string Detail), List<string>>();
        foreach (var requirement in requirements)
        {
            if (requirement.Kind is "EXTERNAL_RUNTIME" or "PLATFORM_COPY")
            {
                AddOnce(program.Contracts, new ParserFact(requirement.Kind == "PLATFORM_COPY" ? "Platform copybook" : "Runtime service",
                    requirement.Operation, "", ParserSource));
                continue;
            }
            var operation = requirement.Operation.ToUpperInvariant();
            var bindings = Bindings(requirement.Evidence);
            foreach (var (kind, name, binding) in bindings)
            {
                switch (kind)
                {
                    case "CICS_PROGRAM" when operation is "LINK" or "XCTL":
                        transfers.Add((operation, name));
                        break;
                    case "SQL_RELATION":
                        if (operation == "DECLARE" && !bindings.Any(b => b.Kind == "SQL_CURSOR")) break;
                        Add(data, ("SQL table", name, ""), operation == "DECLARE" ? "CURSOR" : operation);
                        break;
                    case "CICS_FILE":
                        Add(data, ("CICS file", name, Attribute(binding, "organization") ?? ""), operation);
                        break;
                    case "COBOL_FILE":
                        Add(data, ("COBOL file", name, Attribute(binding, "organization") ?? ""), operation);
                        break;
                    case "CICS_TDQUEUE":
                        Add(data, ("TD queue", name, ""), operation);
                        break;
                    case "CICS_TSQUEUE":
                        Add(data, ("TS queue", name, ""), operation);
                        break;
                    case "CICS_COUNTER":
                        Add(data, ("Named counter", name, ""), operation);
                        break;
                    case "CICS_MAP":
                        var mapset = Attribute(binding, "mapset");
                        AddOnce(program.Screens, new ParserFact("BMS map",
                            mapset is null ? name : $"{name} ({mapset})", operation, ParserSource));
                        break;
                    case "CICS_TRANSACTION":
                        AddOnce(program.Transactions, new ParserFact("Transaction", name, operation, ParserSource));
                        break;
                }
            }
        }
        foreach (var (kind, target) in transfers.Distinct())
            program.Calls.Add(new ParserFact(kind, target, "", ParserSource));
        var transferTargets = transfers.Select(t => t.Target).ToHashSet(StringComparer.OrdinalIgnoreCase);
        var contracts = program.Contracts.Select(c => c.Name).ToHashSet(StringComparer.OrdinalIgnoreCase);
        foreach (var edge in map.Dependencies.Where(d => d.SourceFile == program.Identity))
        {
            var target = Stem(edge.TargetFile);
            if (edge.DependencyType == "COPY")
                AddOnce(program.Copybooks, new ParserFact("Copybook", target, "", ParserSource));
            else if (edge.DependencyType == "CALL" && !transferTargets.Contains(target) && !contracts.Contains(target))
                AddOnce(program.Calls, new ParserFact("CALL", target, "", ParserSource));
        }
        foreach (var ((kind, name, detail), operations) in data)
            program.Data.Add(new ParserFact(kind, name, detail.Length == 0 ? string.Join(", ", operations)
                : $"{string.Join(", ", operations)}; {detail}", ParserSource));
    }

    private static List<(string Kind, string Name, JsonElement Binding)> Bindings(JsonElement statement)
    {
        var list = new List<(string, string, JsonElement)>();
        if (statement.ValueKind != JsonValueKind.Object
            || !statement.TryGetProperty("resourceBindings", out var bindings) || bindings.ValueKind != JsonValueKind.Array)
            return list;
        foreach (var binding in bindings.EnumerateArray())
        {
            if (Text(binding, "kind") is { } kind && Text(binding, "name") is { Length: > 0 } name)
                list.Add((kind, name, binding));
        }
        return list;
    }

    private static string? Attribute(JsonElement binding, string name) =>
        Text(binding, name) ?? (binding.TryGetProperty("attributes", out var attributes) ? Text(attributes, name) : null);

    private static string? Text(JsonElement element, string property) =>
        element.ValueKind == JsonValueKind.Object && element.TryGetProperty(property, out var value)
            && value.ValueKind == JsonValueKind.String ? value.GetString() : null;

    private static void Add(Dictionary<(string, string, string), List<string>> data, (string, string, string) key, string operation)
    {
        if (!data.TryGetValue(key, out var operations)) data[key] = operations = [];
        if (!operations.Contains(operation)) operations.Add(operation);
    }

    private static void AddOnce(List<ParserFact> facts, ParserFact fact)
    {
        if (!facts.Any(f => f.Kind == fact.Kind && string.Equals(f.Name, fact.Name, StringComparison.OrdinalIgnoreCase)))
            facts.Add(fact);
    }

    private static List<ParserJob> ReadJobs(string sourceFolder, string root, string factsDirectory)
    {
        var folder = Path.GetFullPath(sourceFolder);
        var realFolder = Directory.Exists(folder) ? PyCompat.Resolve(folder) : folder;
        var searchRoot = IsUnder(realFolder, root) || IsUnder(folder, root)
            ? Path.Join(factsDirectory, Path.GetRelativePath(root, IsUnder(realFolder, root) ? realFolder : folder))
            : factsDirectory;
        var jobs = new List<ParserJob>();
        if (!Directory.Exists(searchRoot)) return jobs;
        foreach (var path in Directory.EnumerateFiles(searchRoot, "*" + JclEstate.FactsSuffix, SearchOption.AllDirectories)
                     .Order(StringComparer.Ordinal))
        {
            JclJobFacts? facts;
            try { facts = JsonSerializer.Deserialize<JclJobFacts>(File.ReadAllText(path), JclEstate.JsonOptions); }
            catch (Exception ex) when (ex is IOException or UnauthorizedAccessException or JsonException or NotSupportedException) { continue; }
            if (facts?.Job is null) continue;
            var jclPath = Path.GetFullPath(Path.Join(facts.SourceRoot ?? root, facts.Job.File));
            if (!IsUnder(jclPath, folder) && !IsUnder(jclPath, realFolder)) continue;
            var steps = facts.Job.Steps.Select(step =>
            {
                var runs = step.ProgramsRun.ToList();
                return runs.Count > 0 ? $"{step.Name}: {string.Join(", ", runs)}"
                    : step.Kind == JclStepKind.Utility ? $"{step.Name}: {step.Program} (utility)"
                    : $"{step.Name}: {step.Program ?? step.Procedure ?? "unknown"}";
            }).ToList();
            jobs.Add(new ParserJob(facts.Job.Name, Path.GetFileName(facts.Job.File), steps));
        }
        return jobs;
    }

    // Parser edges are authoritative; the model's copybook list only fills programs the parser could not verify.
    public static DependencyMap FallbackDependencyMap(ParserFactsSnapshot snapshot, IEnumerable<CobolAnalysis> analyses, string reason)
    {
        var map = new DependencyMap();
        foreach (var edge in snapshot.Map.Dependencies)
        {
            map.Dependencies.Add(new DependencyRelationship
            {
                SourceFile = edge.SourceFile,
                TargetFile = edge.TargetFile,
                DependencyType = edge.DependencyType,
                LineNumber = edge.LineNumber,
                Context = ParserSource,
            });
        }
        foreach (var (program, copybooks) in snapshot.Map.CopybookUsage) map.CopybookUsage[program] = [.. copybooks];
        map.RuntimeRequirements.AddRange(snapshot.Map.RuntimeRequirements);
        foreach (var analysis in analyses.Where(a => !a.IsCopybook && SourceTypeRegistry.IsCobolProgram(a.FileName)))
        {
            var program = snapshot.For(analysis.FilePath);
            if (program?.Verified == true) continue;
            var source = program?.Identity ?? analysis.FileName;
            var copybooks = analysis.CopybooksReferenced.Where(c => !string.IsNullOrWhiteSpace(c))
                .Select(Stem).Distinct(StringComparer.OrdinalIgnoreCase).ToList();
            if (copybooks.Count == 0) continue;
            map.CopybookUsage[source] = copybooks;
            map.Dependencies.AddRange(copybooks.Select(copybook => new DependencyRelationship
            {
                SourceFile = source,
                TargetFile = copybook,
                DependencyType = "COPY",
                Context = AiSource,
            }));
        }
        foreach (var (program, copybooks) in map.CopybookUsage)
        {
            foreach (var copybook in copybooks)
            {
                if (!map.ReverseDependencies.TryGetValue(copybook, out var users)) map.ReverseDependencies[copybook] = users = [];
                if (!users.Contains(program)) users.Add(program);
            }
        }
        map.Metrics.TotalPrograms = map.CopybookUsage.Keys.Union(map.Dependencies.Select(d => d.SourceFile)).Count();
        map.Metrics.TotalCopybooks = map.ReverseDependencies.Count;
        map.Metrics.TotalDependencies = map.Dependencies.Count;
        map.EvidenceDiagnostics.Add($"The full parser dependency check did not pass: {Shorten(reason)}");
        map.EvidenceDiagnostics.Add("Edges with context 'parser' come from verified Starforge evidence; edges with context 'AI-inferred' come from the model and are not confirmed by the parser.");
        map.EvidenceDiagnostics.AddRange(snapshot.Notes);
        return map;
    }

    public static void AppendSections(StringBuilder sb, ParserFactsSnapshot? snapshot, IEnumerable<CobolAnalysis> analyses)
    {
        sb.AppendLine("## Parser Facts (Starforge)");
        sb.AppendLine();
        if (snapshot is null || !snapshot.Available)
        {
            var reason = snapshot?.Notes.LastOrDefault() ?? "the parser step did not run.";
            sb.AppendLine(CultureInfo.InvariantCulture, $"Parser facts unavailable: {reason.TrimEnd('.')}. Dependencies below are AI-inferred only.");
            sb.AppendLine();
            if (snapshot is not null) AppendGaps(sb, snapshot);
            AppendAiOnly(sb, snapshot, analyses);
            return;
        }

        var verified = snapshot.Programs.Count(p => p.Verified);
        sb.AppendLine(CultureInfo.InvariantCulture,
            $"{verified} of {snapshot.Programs.Count} program(s) have verified parser evidence. Each fact is marked **parser** (read by Starforge from the current source) or **AI-inferred** (from the model, not confirmed by the parser).");
        foreach (var note in snapshot.Notes) sb.AppendLine(CultureInfo.InvariantCulture, $"- {note}");
        sb.AppendLine();

        sb.AppendLine("### Program Inventory");
        sb.AppendLine();
        sb.AppendLine("| Program | Read status | Evidence |");
        sb.AppendLine("|---|---|---|");
        foreach (var p in snapshot.Programs)
            sb.AppendLine(CultureInfo.InvariantCulture, $"| {Cell(p.Identity)} | {p.ReadStatus} | {p.Evidence} |");
        sb.AppendLine();

        var aiCopybooks = AiOnlyCopybooks(snapshot, analyses);
        sb.AppendLine("### Call Map (CALL / LINK / XCTL)");
        sb.AppendLine();
        Table(sb, ["From", "Kind", "To", "Source"], snapshot.Programs.SelectMany(p => p.Calls
            .Select(c => new[] { p.Identity, c.Kind, c.Name, c.Source })));

        sb.AppendLine("### Data Access");
        sb.AppendLine();
        Table(sb, ["Program", "Kind", "Name", "Operations", "Source"], snapshot.Programs.SelectMany(p => p.Data
                .Select(d => new[] { p.Identity, d.Kind, d.Name, d.Detail, d.Source })
            .Concat(p.Copybooks.Select(c => new[] { p.Identity, "Copybook", c.Name, "", c.Source }))
            .Concat(aiCopybooks.Where(a => a.Program == p).Select(a => new[] { p.Identity, "Copybook", a.Name, "", AiSource }))));

        sb.AppendLine("### CICS Transactions and Screens");
        sb.AppendLine();
        Table(sb, ["Program", "Kind", "Name", "Commands", "Source"], snapshot.Programs.SelectMany(p => p.Transactions
            .Concat(p.Screens).Select(f => new[] { p.Identity, f.Kind, f.Name, f.Detail, f.Source })));

        sb.AppendLine("### Batch Jobs (JCL)");
        sb.AppendLine();
        Table(sb, ["Job", "File", "Steps", "Source"], snapshot.Jobs.Select(j =>
            new[] { j.Name, j.File, string.Join("; ", j.Steps), ParserSource }));

        sb.AppendLine("### Platform Contracts");
        sb.AppendLine();
        Table(sb, ["Program", "Kind", "Contract", "Source"], snapshot.Programs.SelectMany(p => p.Contracts
            .Select(c => new[] { p.Identity, c.Kind, c.Name, c.Source })));

        AppendGaps(sb, snapshot);
    }

    private static void AppendGaps(StringBuilder sb, ParserFactsSnapshot snapshot)
    {
        sb.AppendLine("### Gaps");
        sb.AppendLine();
        var gaps = snapshot.Programs.Where(p => p.Gaps.Count > 0).ToList();
        if (gaps.Count == 0)
        {
            sb.AppendLine("None found.");
            sb.AppendLine();
            return;
        }
        foreach (var p in gaps)
            sb.AppendLine(CultureInfo.InvariantCulture, $"- **{p.Identity}** ({p.Evidence}): {string.Join(" ", p.Gaps)}");
        sb.AppendLine();
    }

    private static void AppendAiOnly(StringBuilder sb, ParserFactsSnapshot? snapshot, IEnumerable<CobolAnalysis> analyses)
    {
        sb.AppendLine("### Copybooks (AI-inferred)");
        sb.AppendLine();
        Table(sb, ["Program", "Copybook", "Source"], analyses.Where(a => !a.IsCopybook)
            .SelectMany(a => a.CopybooksReferenced.Where(c => !string.IsNullOrWhiteSpace(c)).Select(Stem)
                .Distinct(StringComparer.OrdinalIgnoreCase)
                .Select(c => new[] { snapshot?.For(a.FilePath)?.Identity ?? a.FileName, c, AiSource })));
    }

    private static List<(ParserProgram Program, string Name)> AiOnlyCopybooks(ParserFactsSnapshot snapshot, IEnumerable<CobolAnalysis> analyses)
    {
        var list = new List<(ParserProgram, string)>();
        foreach (var analysis in analyses.Where(a => !a.IsCopybook))
        {
            if (snapshot.For(analysis.FilePath) is not { } program) continue;
            var known = program.Copybooks.Select(c => c.Name).ToHashSet(StringComparer.OrdinalIgnoreCase);
            foreach (var copybook in analysis.CopybooksReferenced.Where(c => !string.IsNullOrWhiteSpace(c)).Select(Stem)
                         .Distinct(StringComparer.OrdinalIgnoreCase))
            {
                if (!known.Contains(copybook)) list.Add((program, copybook));
            }
        }
        return list;
    }

    // A short, bounded block for the business-logic prompt; empty when the parser has nothing current for the file.
    public static string PromptBlock(ParserProgram? program)
    {
        if (program is null || program.Evidence is not (Verified or NotVerified)) return "";
        var sb = new StringBuilder();
        sb.AppendLine(program.Verified
            ? "## Parser Facts (Starforge, verified against this source)"
            : "## Parser Facts (Starforge, partial: the parser could not verify everything)");
        sb.AppendLine("Use these facts when you describe calls, data access and screens. Do not contradict them; do not guess beyond them.");
        sb.AppendLine(CultureInfo.InvariantCulture, $"- Read status: {program.ReadStatus}");
        Line(sb, "Calls", program.Calls.Select(c => $"{c.Kind} {c.Name}"));
        Line(sb, "SQL tables", program.Data.Where(d => d.Kind == "SQL table").Select(d => $"{d.Name} ({d.Detail})"));
        Line(sb, "Files and queues", program.Data.Where(d => d.Kind != "SQL table").Select(d => $"{d.Name} [{d.Kind}] ({d.Detail})"));
        Line(sb, "Screens", program.Screens.Select(s => s.Name));
        Line(sb, "Transactions", program.Transactions.Select(t => t.Name));
        Line(sb, "Copybooks", program.Copybooks.Select(c => c.Name));
        Line(sb, "Platform contracts", program.Contracts.Select(c => c.Name));
        var text = sb.ToString().TrimEnd();
        return text.Length <= PromptBudget ? text : text[..(PromptBudget - 15)].TrimEnd() + "\n- (truncated)";
    }

    private static void Line(StringBuilder sb, string label, IEnumerable<string> values)
    {
        var all = values.Distinct(StringComparer.OrdinalIgnoreCase).ToList();
        if (all.Count == 0) return;
        var shown = string.Join(", ", all.Take(PromptListLimit));
        sb.AppendLine(all.Count > PromptListLimit
            ? string.Format(CultureInfo.InvariantCulture, "- {0}: {1} (+{2} more)", label, shown, all.Count - PromptListLimit)
            : string.Format(CultureInfo.InvariantCulture, "- {0}: {1}", label, shown));
    }

    private static void Table(StringBuilder sb, string[] headers, IEnumerable<string[]> rows)
    {
        var list = rows.ToList();
        if (list.Count == 0)
        {
            sb.AppendLine("None found.");
            sb.AppendLine();
            return;
        }
        sb.AppendLine("| " + string.Join(" | ", headers) + " |");
        sb.AppendLine("|" + string.Concat(headers.Select(_ => "---|")));
        foreach (var row in list) sb.AppendLine("| " + string.Join(" | ", row.Select(Cell)) + " |");
        sb.AppendLine();
    }

    private static string Cell(string value) => value.Replace("|", "\\|", StringComparison.Ordinal).Replace('\n', ' ');

    private static string Shorten(string value)
    {
        var line = value.Replace('\n', ' ').Trim();
        return line.Length <= 160 ? line : line[..157] + "...";
    }

    private static string Stem(string name) => Path.GetFileNameWithoutExtension(name.Trim().Trim('\'', '"'));

    private static string Sha256(string path)
    {
        try { return Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(path))); }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException) { return ""; }
    }

    private static bool IsUnder(string path, string root)
    {
        var relative = Path.GetRelativePath(root, path);
        return relative != ".." && !Path.IsPathRooted(relative)
            && !relative.StartsWith(".." + Path.DirectorySeparatorChar, StringComparison.Ordinal);
    }
}

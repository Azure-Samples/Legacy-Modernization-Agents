// Keeps structural-context prompt injection consistent across converter agents.

namespace CobolToQuarkusMigration.Helpers;

using System.Text;
using Microsoft.Extensions.Logging;
using CobolToQuarkusMigration.Helpers.PromptProjections;
using CobolToQuarkusMigration.Jcl.Generation;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Agents;

public static class RektPromptInjector
{
    /// <summary>The given root, or the one <see cref="RepositoryRootLocator.Find"/> reports.</summary>
    public static DirectoryInfo? ResolveRepositoryRoot(string? repositoryRoot) =>
        (repositoryRoot ?? RepositoryRootLocator.Find()) is { } root ? new DirectoryInfo(root) : null;

    public static string ResolveSourceFolder(string? sourceDirectory) =>
        sourceDirectory ?? Environment.GetEnvironmentVariable("COBOL_SOURCE_FOLDER") ?? "source";

    public static async Task InjectAsync(
        StringBuilder sb,
        string targetLanguage,
        string fileName,
        string agentName,
        int? runId,
        ILogger? logger = null,
        string? sourceDirectory = null,
        string? repositoryRoot = null,
        bool verifiedDraftContext = false,
        string javaFramework = "Quarkus")
    {
        var repoRoot = repositoryRoot ?? AppContext.BaseDirectory;
        var d = ResolveRepositoryRoot(repositoryRoot);
        if (d == null)
        {
            if (verifiedDraftContext)
                throw new InvalidDataException("Required draft COPY context cannot be loaded without a verified repository root.");
            AppendAssistedAssumptions(sb, fileName, targetLanguage, logger);
            logger?.LogWarning("[RektPromptInjector] Could not find repo root (no REPO_ROOT, no doctor.sh above {Base} or the working directory)", repoRoot);
            return;
        }

        var srcFolder = ResolveSourceFolder(sourceDirectory);

        // On by default. Measured on a 36-program estate with reverse engineering held constant
        // and only this varying: mean parity rose from 0.859 to 0.957, 28 of 32 scored programs
        // improved, and the three that had been below the conversion threshold all cleared it.
        // Withholding the structural facts the parser already produced, and then scoring the
        // output against those same facts, was never a defensible default.
        //
        // Set ENABLE_REKT_CONTEXT=false to convert without it, which is worth doing when
        // comparing against a previous run that had no REKT data.
        var enabled = IsEnabled(Environment.GetEnvironmentVariable("ENABLE_REKT_CONTEXT"));

        var runtimeProgram = ResolveSourceRelativePath(d.FullName, srcFolder, fileName);
        if (runtimeProgram is not null && SourceTypeRegistry.IsCobolProgram(Path.GetFileName(runtimeProgram)))
        {
            var sourceRoot = Path.IsPathRooted(srcFolder) ? srcFolder : Path.Combine(d.FullName, srcFolder);
            sb.Append(VerifiedRuntimeContext.Build(ConversionEligibility.FactsDirectory(d.FullName), sourceRoot, runtimeProgram, targetLanguage));
            if (!verifiedDraftContext)
                sb.Append(VerifiedCopybookContext.BuildUnconverted(ConversionEligibility.FactsDirectory(d.FullName), sourceRoot, runtimeProgram));
        }

        var policy = TargetRuntimePolicy.Block(Environment.GetEnvironmentVariable(TargetRuntimePolicy.EnvironmentVariable), d.FullName);
        if (policy.Length > 0)
        {
            sb.Append(policy);
            logger?.LogInformation("[RektPromptInjector] Injected target runtime policy for {File}", fileName);
        }

        try
        {
            logger?.LogInformation("[RektPromptInjector] Repo root: {Root}, source: {Src}, file: {File}",
                d.FullName, srcFolder, fileName);

            // Assigned before any structural context, and independently of it: a program still
            // needs a namespace when REKT is switched off, and leaving the choice to the model
            // scattered one estate across five unrelated roots.
            var relativePath = ResolveSourceRelativePath(d.FullName, srcFolder, fileName);
            fileName = relativePath ?? fileName;
            sb.AppendLine();
            sb.AppendLine(PromptLoader.LoadSectionValidated(
                "RektContext", "NamespacePolicy", new Dictionary<string, string>
                {
                    // A copybook's types are what programs import from the shared namespace.
                    ["ProgramNamespace"] = SourceTypeRegistry.IsCopybook(Path.GetFileName(fileName))
                        ? ConversionNamespacePolicy.ForSharedTypes(targetLanguage)
                        : ConversionNamespacePolicy.ForProgram(targetLanguage, relativePath),
                    ["SharedNamespace"] = ConversionNamespacePolicy.ForSharedTypes(targetLanguage),
                }));
            if (verifiedDraftContext)
            {
                var sourceRoot = Path.IsPathRooted(srcFolder) ? srcFolder : Path.Combine(d.FullName, srcFolder);
                sb.Append(VerifiedCopybookContext.Build(ConversionEligibility.FactsDirectory(d.FullName), sourceRoot, fileName));
                return;
            }

            if (enabled)
            {
                var fallback = string.Equals(
                    Environment.GetEnvironmentVariable("STRUCTURAL_FALLBACK_TO_AI"),
                    "true",
                    StringComparison.OrdinalIgnoreCase);

                bool factsInjected = false;
                if (JavaConverterProjection.IsEnabled())
                {
                    var factsDir = ConversionEligibility.FactsDirectory(d.FullName);
                    ProgramFacts? facts;
                    Func<string>? builder = null;
                    if (string.Equals(targetLanguage, "C#", StringComparison.OrdinalIgnoreCase)
                        || string.Equals(targetLanguage, "CSharp", StringComparison.OrdinalIgnoreCase))
                    {
                        facts = CSharpConverterProjection.TryLoad(factsDir, fileName);
                        if (facts is not null)
                        {
                            var capturedFacts = facts;
                            builder = () => CSharpConverterProjection.BuildPromptBlock(capturedFacts);
                        }
                    }
                    else
                    {
                        facts = JavaConverterProjection.TryLoad(factsDir, fileName);
                        if (facts is not null)
                        {
                            var capturedFacts = facts;
                            builder = () => JavaConverterProjection.BuildPromptBlock(capturedFacts, javaFramework);
                        }
                    }

                    if (facts is not null && builder is not null)
                    {
                        ProgramFacts nonNullFacts = facts;
                        var (projectionBlock, _, projectionHash, wasCacheHit) =
                            ProjectionCache.GetOrBuild(
                                javaFramework == "Spring" && targetLanguage == "Java" ? "Java-Spring" : targetLanguage,
                                nonNullFacts, builder, runId, logger);
                        var projectionTokens = TokenHelper.EstimateTokens(projectionBlock);
                        sb.AppendLine();
                        sb.AppendLine(projectionBlock);
                        factsInjected = true;
                        logger?.LogInformation(
                            "[RektPromptInjector] Injected program-facts projection for {File} (target={Lang}, schema={Schema}, confidence={Conf}, warnings={Warn}, hash={Hash}, cacheHit={Hit})",
                            fileName, targetLanguage, nonNullFacts.SchemaVersion, nonNullFacts.Confidence, nonNullFacts.Warnings.Count, projectionHash.Substring(0, 12), wasCacheHit);
                        logger?.LogInformation(
                            "[RektPromptInjector] PROJECTION_METRICS projectionMode=projection agent={Agent} file={File} projectionTokens={ProjTok} rawRektTokens=0 reductionPercent=n/a",
                            agentName, fileName, projectionTokens);
                        MetricsSink.Emit(runId?.ToString(), new
                        {
                            Agent = agentName,
                            Event = "projection_metrics",
                            ContextId = AiLoopEvents.PreparedContext(agentName, fileName, "projection", projectionBlock),
                            File = fileName,
                            TargetLanguage = targetLanguage,
                            ProjectionMode = "projection",
                            ProjectionTokens = projectionTokens,
                            RawRektTokens = 0,
                            ProjectionHash = projectionHash,
                            ProjectionCacheHit = wasCacheHit,
                            FactsSchema = nonNullFacts.SchemaVersion,
                            FactsConfidence = nonNullFacts.Confidence,
                            FactsWarnings = nonNullFacts.Warnings.Count
                        });
                    }
                    else
                    {
                        logger?.LogInformation(
                            "[RektPromptInjector] _USE_PROGRAM_FACTS=true but no facts.json for {File} (target={Lang}) — falling back to raw-AST path",
                            fileName, targetLanguage);
                    }
                }

                if (!factsInjected)
                {
                    try
                    {
                        var provider = new StructuralContextProvider(d.FullName, srcFolder, fallbackToAi: fallback);
                        var sc = await provider.GetAsync(fileName);
                        var hasContext = sc.Context.Sections.Count > 0
                            || sc.Context.CallTargets.Count > 0
                            || sc.Context.CopybookUsage.Count > 0
                            || sc.Context.DataStructure.Count > 0
                            || sc.Context.SqlStatements.Count > 0
                            || sc.Context.TargetPlan != null;
                        if (hasContext)
                        {
                            var rektBuilder = new StringBuilder();
                            rektBuilder.AppendLine();
                            rektBuilder.AppendLine(PromptLoader.LoadSectionValidated(
                                "RektContext", "CommonPolicy", new Dictionary<string, string>
                                {
                                    ["SourceMetadata"] = string.Empty
                                }));
                            rektBuilder.AppendLine(PromptLoader.LoadSectionValidated(
                                javaFramework == "Spring" && targetLanguage == "Java" ? "JavaSpringConverter" : "RektContext",
                                javaFramework == "Spring" && targetLanguage == "Java" ? "StructuralPolicy" : "RawTargetPolicy",
                                new Dictionary<string, string>()));
                            rektBuilder.Append(SyntheticLayoutNotice.Build(
                                StubWarningsFor(sc.Context.CopybookUsage, d.FullName, srcFolder)));
                            rektBuilder.AppendLine(RektContextFormatter.ToPromptBlock(sc));
                            var rektBlock = rektBuilder.ToString();
                            var rawRektTokens = TokenHelper.EstimateTokens(rektBlock);
                            sb.Append(rektBlock);
                            logger?.LogInformation("[RektPromptInjector] Injected REKT context for {File} (provenance={Prov}, confidence={Conf:F2})",
                                fileName, sc.Provenance, sc.Confidence);
                            logger?.LogInformation(
                                "[RektPromptInjector] PROJECTION_METRICS projectionMode=raw-rekt agent={Agent} file={File} projectionTokens=0 rawRektTokens={RawTok} reductionPercent=n/a",
                                agentName, fileName, rawRektTokens);
                            MetricsSink.Emit(runId?.ToString(), new
                            {
                                Agent = agentName,
                                Event = "projection_metrics",
                                ContextId = AiLoopEvents.PreparedContext(agentName, fileName, "raw-rekt", rektBlock),
                                File = fileName,
                                TargetLanguage = targetLanguage,
                                ProjectionMode = "raw-rekt",
                                ProjectionTokens = 0,
                                RawRektTokens = rawRektTokens,
                                RektProvenance = sc.Provenance.ToString(),
                                RektConfidence = sc.Confidence
                            });
                        }
                        else
                        {
                            logger?.LogWarning(
                                "[RektPromptInjector] NO REKT DATA for {File} — sections={Sec}, calls={Call}, data={Data}, copybooks={Cpy}. " +
                                "Run './doctor.sh rekt-full' first to populate output/rekt/. Conversion will proceed without structural facts.",
                                fileName, sc.Context.Sections.Count, sc.Context.CallTargets.Count,
                                sc.Context.DataStructure.Count, sc.Context.CopybookUsage.Count);
                            MetricsSink.Emit(runId?.ToString(), new
                            {
                                Agent = agentName,
                                Event = "projection_metrics",
                                ContextId = AiLoopEvents.PreparedContext(agentName, fileName, "none"),
                                File = fileName,
                                TargetLanguage = targetLanguage,
                                ProjectionMode = "none",
                                ProjectionTokens = 0,
                                RawRektTokens = 0,
                                RektProvenance = sc.Provenance.ToString()
                            });
                        }
                    }
                    catch (Exception ex)
                    {
                        logger?.LogWarning(
                            "[RektPromptInjector] REKT injection FAILED for {File}: {Msg}. Conversion will proceed without structural facts.",
                            fileName, ex.Message);
                    }
                }
            }
            else
            {
                logger?.LogInformation(
                    "[RektPromptInjector] REKT injection turned off by ENABLE_REKT_CONTEXT=false. "
                    + "Conversion will use reverse-engineering context only; measured parity is "
                    + "about ten points lower without the structural facts.");
            }

            try
            {
                // Replaces the shared-types block, which told every file not to declare these
                // types and told none of them to declare it. Each file needs the type to compile,
                // so each declared it — seven copies of one record. Ownership is now assigned.
                var ownership = CopybookOwnershipRegistryHolder.GetOrBuild(d.FullName, srcFolder);
                var ownershipBlock = ownership.ToPromptBlock(Path.GetFileName(fileName), targetLanguage);
                if (!string.IsNullOrEmpty(ownershipBlock))
                {
                    sb.Append(ownershipBlock);
                    logger?.LogInformation(
                        "[RektPromptInjector] Injected copybook ownership for {File} ({Count} owned copybooks estate-wide)",
                        fileName, ownership.Ownerships.Count);
                }
            }
            catch (Exception ex)
            {
                logger?.LogWarning("[RektPromptInjector] Copybook-ownership injection failed for {File}: {Msg}", fileName, ex.Message);
            }

            try
            {
                var callTargets = CallTargetRegistryHolder.GetOrBuild(d.FullName, srcFolder);
                var contractBlock = callTargets.ToPromptBlock(Path.GetFileName(fileName), targetLanguage);
                if (!string.IsNullOrEmpty(contractBlock))
                {
                    sb.Append(contractBlock);
                    logger?.LogInformation(
                        "[RektPromptInjector] Injected call-target contracts for {File} ({Count} known targets)",
                        fileName, callTargets.Contracts.Count);
                }
            }
            catch (Exception ex)
            {
                logger?.LogWarning(
                    "[RektPromptInjector] Call-target contract injection failed for {File}: {Msg}",
                    fileName, ex.Message);
            }

            // JCL runs programs, so a copybook sharing a program's name must not be handed its
            // batch contract.
            if (JclBatchProgramsHolder.Enabled && !SourceTypeRegistry.IsCopybook(Path.GetFileName(fileName)))
            {
                try
                {
                    var batch = JclBatchProgramsHolder.GetOrBuild(d.FullName, srcFolder);
                    var stem = Path.GetFileNameWithoutExtension(Path.GetFileName(fileName));
                    var batchBlock = batch.ToPromptBlock(stem, targetLanguage);
                    if (!string.IsNullOrEmpty(batchBlock))
                    {
                        sb.Append(batchBlock);
                        logger?.LogInformation("[RektPromptInjector] Injected the batch-program contract for {File}", fileName);
                    }
                }
                // Reading and parsing the estate's JCL; anything else reaches the outer catch.
                catch (Exception ex) when (ex is IOException or UnauthorizedAccessException
                                               or InvalidOperationException or FormatException or ArgumentException)
                {
                    logger?.LogWarning("[RektPromptInjector] Batch-program contract injection failed for {File}: {Msg}", fileName, ex.Message);
                }
            }
        }
        catch (Exception ex) when (!verifiedDraftContext)
        {
            // Deliberately broad, and the outermost of three. Everything this method does is
            // additive context for a prompt: a conversion without it is weaker, a conversion that
            // throws here produces nothing at all. No failure in assembling context is worth
            // ending a run that would otherwise succeed, so the type is not narrowed.
            logger?.LogDebug("[RektPromptInjector] Could not locate repo root for {File}: {Msg}", fileName, ex.Message);
        }

        // Assisted runs: the program's explicit assumptions and boundary methods. Kept outside the
        // additive-context catch so optional context failures cannot skip it and assumption errors
        // stop this conversion instead of letting the model guess the behaviour.
        AppendAssistedAssumptions(sb, runtimeProgram ?? fileName, targetLanguage, logger);
    }

    private static void AppendAssistedAssumptions(
        StringBuilder sb,
        string programIdentity,
        string targetLanguage,
        ILogger? logger)
    {
        var assumptionBlock = AssistedConversionScope.PromptBlock(programIdentity, targetLanguage);
        if (assumptionBlock.Length > 0)
        {
            sb.Append(assumptionBlock);
            logger?.LogInformation("[RektPromptInjector] Injected assisted assumptions for {File}", programIdentity);
        }
    }
    /// <summary>
    /// Structural context is injected unless it is explicitly switched off. Only the literal
    /// "false" disables it: an unset, empty or unrecognised value leaves it on, so a typo in the
    /// configuration cannot quietly return a run to the weaker behaviour.
    /// </summary>
    internal static bool IsEnabled(string? configured) =>
        string.IsNullOrWhiteSpace(configured)
        || !string.Equals(configured.Trim(), "false", StringComparison.OrdinalIgnoreCase);

    // Basenames shared by multiple programs require explicit source-path metadata.
    private static string? ResolveSourceRelativePath(string repoRoot, string sourceFolder, string fileName)
    {
        // An absolute COBOL_SOURCE_FOLDER is meant to win outright rather than be appended to the
        // repository root. Stating that with a test rather than relying on Path.Combine's
        // argument-dropping makes the intent readable and the behaviour identical.
        var root = Path.IsPathRooted(sourceFolder) ? sourceFolder : Path.Join(repoRoot, sourceFolder);
        if (!Directory.Exists(root)) return null;
        if (Path.IsPathRooted(fileName) || fileName.Replace('\\', '/').Contains('/'))
            return SourcePathHelper.RelativeToSource(fileName, root);

        var bare = Path.GetFileName(fileName);
        if (string.IsNullOrEmpty(bare)) return null;

        try
        {
            var matches = Directory
                .EnumerateFiles(root, bare, SearchOption.AllDirectories)
                .Where(p => !SourceTypeRegistry.IsScratchPath(Path.GetRelativePath(root, p)))
                .Take(2).ToList();
            var match = matches.Count == 1 ? matches[0] : null;

            return match is null
                ? null
                : Path.GetRelativePath(root, match).Replace(Path.DirectorySeparatorChar, '/');
        }
        catch (IOException)
        {
            return null;
        }
        catch (UnauthorizedAccessException)
        {
            return null;
        }
    }

    /// <summary>
    /// Names the copybooks this program uses whose layouts were synthesised rather than parsed.
    /// The facts path reads them from program-facts.json; the raw-AST path has no facts file, so
    /// it recovers the same answer by matching the program's copybook usage against the stub
    /// catalog on disk.
    /// </summary>
    private static IReadOnlyList<string> StubWarningsFor(
        IReadOnlyList<string> copybooksUsed, string repoRoot, string sourceFolder)
    {
        if (copybooksUsed.Count == 0) return Array.Empty<string>();

        var catalog = StubCopybookCatalog.Load(repoRoot, sourceFolder);
        if (catalog.Copybooks.Count == 0) return Array.Empty<string>();

        var stubs = catalog.Copybooks.ToHashSet(StringComparer.OrdinalIgnoreCase);
        return copybooksUsed
            .Select(name => Path.GetFileNameWithoutExtension(name.Trim()))
            .Where(stubs.Contains)
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Select(name => $"generated-copybook-stub:{name.ToUpperInvariant()}")
            .ToList();
    }
}

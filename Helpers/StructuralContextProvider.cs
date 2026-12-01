// Resolves structural context from REKT, deterministic readers, or the optional LLM fallback.

using System.Collections.Concurrent;
using System.Text.Json;

namespace CobolToQuarkusMigration.Helpers;

public sealed class StructuralContextProvider
{
    private readonly string _repoRoot;
    private readonly string _sourceFolder;
    private readonly RektContextLoader _loader;
    private readonly Func<string, string, Task<RektContext?>>? _llmFallback;
    private readonly ConcurrentDictionary<string, StructuralContext> _cache = new(StringComparer.OrdinalIgnoreCase);
    private readonly bool _fallbackToAi;
    private readonly string _llmCacheDir;
    private readonly Lazy<Dictionary<string, string?>> _uniqueProgramPathsByBasename;

    public StructuralContextProvider(
        string repoRoot,
        string sourceFolder,
        bool fallbackToAi,
        Func<string, string, Task<RektContext?>>? llmFallback = null)
    {
        _repoRoot = repoRoot;
        _sourceFolder = sourceFolder;
        _loader = new RektContextLoader(repoRoot);
        _llmFallback = llmFallback;
        _fallbackToAi = fallbackToAi;
        _llmCacheDir = Path.Combine(ConversionEligibility.FactsDirectory(repoRoot), "llm-derived");
        Directory.CreateDirectory(_llmCacheDir);
        _uniqueProgramPathsByBasename = new Lazy<Dictionary<string, string?>>(IndexUniqueProgramPaths);
    }

    public RektContextLoader Loader => _loader;

    public async Task<StructuralContext> GetAsync(string programFileName)
    {
        if (_cache.TryGetValue(programFileName, out var cached)) return cached;

        var sc = await ResolveAsync(programFileName);
        _cache[programFileName] = sc;
        return sc;
    }

    private async Task<StructuralContext> ResolveAsync(string programFileName)
    {
        // 1) Non-COBOL artefacts: dispatch to deterministic readers.
        var ext = Path.GetExtension(programFileName).ToLowerInvariant();
        var srcPath = Path.Combine(_repoRoot, _sourceFolder, SourcePathHelper.ToOsRelativePath(programFileName));
        if (SourceTypeRegistry.IsCopybook(programFileName) && File.Exists(srcPath))
        {
            var text = await File.ReadAllTextAsync(srcPath);
            var members = CopybookMemberContract.Parse(text, NamingHelper.DeriveClassNameFromCobolFile(programFileName));
            return new StructuralContext
            {
                Program = programFileName,
                Provenance = StructuralProvenance.SourceDeclared,
                Confidence = 0.8,
                Context = new RektContext
                {
                    Program = programFileName,
                    IsCopybook = true,
                    DataStructure = members.Select(m => new RektDataItem
                    {
                        Name = m.CobolName,
                        Level = m.Level
                    }).ToList()
                },
                Notes = "Direct copybook members only; nested COPY expansion and storage-layout equivalence are not measured."
            };
        }
        if (ext is ".bms")
        {
            var mapset = BmsReader.ParseFile(srcPath);
            if (mapset != null)
            {
                return new StructuralContext
                {
                    Program = programFileName,
                    Provenance = StructuralProvenance.RektNative,
                    Confidence = 0.95,
                    Context = BmsReader.ToRektContext(mapset),
                    Notes = $"BMS mapset '{mapset.Name}' with {mapset.Maps.Count} map(s).",
                };
            }
        }
        if (ext is ".dbd")
        {
            var dbd = ImsDbdReader.ParseFile(srcPath);
            if (dbd != null)
            {
                return new StructuralContext
                {
                    Program = programFileName,
                    Provenance = StructuralProvenance.RektNative,
                    Confidence = 0.95,
                    Context = ImsDbdReader.ToRektContext(dbd),
                    Notes = $"IMS DBD '{dbd.Name}' with {dbd.Segments.Count} segment(s).",
                };
            }
        }
        if (ext is ".psb")
        {
            var psb = ImsPsbReader.ParseFile(srcPath);
            if (psb != null)
            {
                var ctx = new RektContext
                {
                    Program = programFileName,
                    IsCopybook = false,
                };
                foreach (var pcb in psb.Pcbs)
                {
                    ctx.CallTargets.Add(new RektCallTarget { TargetProgram = pcb.DbdName });
                    foreach (var s in pcb.Sensegs)
                        ctx.Sections.Add(new RektSection { Name = s.Name });
                }
                return new StructuralContext
                {
                    Program = programFileName,
                    Provenance = StructuralProvenance.RektNative,
                    Confidence = 0.9,
                    Context = ctx,
                    Notes = $"IMS PSB '{psb.Name}' with {psb.Pcbs.Count} PCB(s).",
                };
            }
        }

        // 2) COBOL — try REKT JSON.
        var unexpandedSource = await ReadUnexpandedProgramSourceAsync(programFileName, srcPath);
        var rekt = _loader.Load(programFileName, _sourceFolder);
        var hasFullAst = rekt.Sections.Count > 0;
        var hasDeps = rekt.CallTargets.Count > 0 || rekt.CopybookUsage.Count > 0;

        if (hasFullAst)
        {
            return new StructuralContext
            {
                Program = programFileName,
                Provenance = StructuralProvenance.RektNative,
                Confidence = 0.95,
                Context = rekt,
                UnexpandedSource = unexpandedSource,
            };
        }

        if (hasDeps && !_fallbackToAi)
        {
            return new StructuralContext
            {
                Program = programFileName,
                Provenance = StructuralProvenance.RektPartial,
                Confidence = 0.55,
                Context = rekt,
                UnexpandedSource = unexpandedSource,
                Notes = "REKT parsed dependencies only (AST writer NPE). Structure missing — converter should derive from source.",
            };
        }

        // 3) LLM fallback — opt-in.
        if (_fallbackToAi && _llmFallback != null)
        {
            // Disk cache check
            var cachePath = Path.Combine(_llmCacheDir, programFileName.Replace('/', '_') + ".json");
            RektContext? extracted = null;
            if (File.Exists(cachePath))
            {
                try
                {
                    extracted = JsonSerializer.Deserialize<RektContext>(File.ReadAllText(cachePath));
                }
                catch { /* cache corrupted — re-run */ }
            }
            if (extracted is null && unexpandedSource is not null)
            {
                extracted = await _llmFallback(programFileName, unexpandedSource);
                if (extracted != null)
                {
                    try { File.WriteAllText(cachePath, JsonSerializer.Serialize(extracted, new JsonSerializerOptions { WriteIndented = true })); } catch { }
                }
            }
            if (extracted != null)
            {
                // Merge with deps if we had them
                if (hasDeps)
                {
                    extracted.CallTargets = extracted.CallTargets
                        .Concat(rekt.CallTargets.Where(c =>
                            !extracted.CallTargets.Any(e => e.TargetProgram == c.TargetProgram)))
                        .ToList();
                    extracted.CopybookUsage = extracted.CopybookUsage
                        .Concat(rekt.CopybookUsage.Where(c => !extracted.CopybookUsage.Contains(c, StringComparer.OrdinalIgnoreCase)))
                        .ToList();
                }
                extracted.Program = programFileName;
                extracted.TargetPlan = rekt.TargetPlan;
                return new StructuralContext
                {
                    Program = programFileName,
                    Provenance = StructuralProvenance.LlmExtracted,
                    Confidence = 0.45,
                    Context = extracted,
                    UnexpandedSource = unexpandedSource,
                    Notes = "Structure extracted by StructuralExtractorAgent — treat as hypothesis, verify against source.",
                };
            }
        }

        // 4) Nothing.
        return new StructuralContext
        {
            Program = programFileName,
            Provenance = hasDeps ? StructuralProvenance.RektPartial : StructuralProvenance.None,
            Confidence = hasDeps ? 0.4 : 0.1,
            Context = rekt,
            UnexpandedSource = unexpandedSource,
            Notes = hasDeps
                ? "Only dependency edges available. Converter should re-derive sections/paragraphs from source."
                : "No structural context — converter operates on raw source only.",
        };
    }

    private async Task<string?> ReadUnexpandedProgramSourceAsync(string programFileName, string directPath)
    {
        var resolvedPath = File.Exists(directPath) ? directPath : ResolveUniqueBasenamePath(programFileName);
        if (resolvedPath is null) return null;

        try
        {
            return await CobolSourceReader.ReadAsync(resolvedPath);
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
            return null;
        }
    }

    // Ambiguous basenames map to null so nested duplicate filenames never bind to the wrong program's text.
    private string? ResolveUniqueBasenamePath(string programFileName)
    {
        var normalized = SourcePathHelper.NormalizeRelativePath(programFileName);
        if (normalized.Length == 0 || normalized.Contains('/')) return null;

        return _uniqueProgramPathsByBasename.Value.GetValueOrDefault(normalized);
    }

    private Dictionary<string, string?> IndexUniqueProgramPaths()
    {
        var map = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase);
        var sourceRoot = Path.Combine(_repoRoot, _sourceFolder);
        if (!Directory.Exists(sourceRoot)) return map;

        foreach (var path in SourceTypeRegistry.EnumerateProgramFiles(sourceRoot))
        {
            var basename = Path.GetFileName(path);
            map[basename] = map.ContainsKey(basename) ? null : path;
        }

        return map;
    }
}

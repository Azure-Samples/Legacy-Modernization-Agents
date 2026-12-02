using System.Security.Cryptography;
using System.Text.Json.Nodes;
using CobolToQuarkusMigration.Agents.Infrastructure.Rekt;
using CobolToQuarkusMigration.Helpers;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// Keeps dependency-evidence.json free of machine-specific roots while resolving portable and relocated paths safely.
public static class DependencyEvidencePaths
{
    public const string OutputPrefix = "$output/";
    public const string WorkspacePrefix = "$workspace/";

    public static string ToPosix(string path) => path.Replace('\\', '/');

    public static string ToOsPath(string relativePath) =>
        relativePath.Replace('\\', Path.DirectorySeparatorChar).Replace('/', Path.DirectorySeparatorChar);

    public static bool IsWindowsDriveOrUnc(string? path) =>
        path is { Length: >= 3 } && char.IsAsciiLetter(path[0]) && path[1] == ':' && path[2] is '\\' or '/'
        || path is { Length: >= 2 } && path[0] == '\\' && path[1] == '\\';

    // Recognizes Unix, container, and Windows drive/UNC roots regardless of the current host OS.
    public static bool IsAnyPlatformAbsolute(string? path) =>
        path is { Length: > 0 } && (path[0] == '/' || IsWindowsDriveOrUnc(path) || Path.IsPathFullyQualified(path));

    public static bool IsCurrentOsAbsolute(string? path) =>
        path is { Length: > 0 } && Path.IsPathFullyQualified(path);

    public static bool HasTraversalSegment(string? path) =>
        !string.IsNullOrEmpty(path)
        && ToPosix(path).Split('/', StringSplitOptions.RemoveEmptyEntries).Any(segment => segment == "..");

    public static bool HasDotSegments(string? path) =>
        !string.IsNullOrEmpty(path)
        && ToPosix(path).Split('/', StringSplitOptions.RemoveEmptyEntries).Any(segment => segment is "." or "..");

    // Extracts the leaf name across both '/' and '\' so Windows exports validate on Unix and vice versa.
    public static string FileName(string? path)
    {
        if (string.IsNullOrEmpty(path)) return "";
        var normalized = ToPosix(path).TrimEnd('/');
        var slash = normalized.LastIndexOf('/');
        return slash >= 0 ? normalized[(slash + 1)..] : normalized;
    }

    public static string? InferWorkspaceRoot(string? sourceRoot, string? factsDirectory)
    {
        if (!string.IsNullOrWhiteSpace(factsDirectory) && IsCurrentOsAbsolute(factsDirectory))
        {
            var fullFacts = TrimTrailingSeparators(Path.GetFullPath(factsDirectory));
            var posixFacts = ToPosix(fullFacts);
            if (posixFacts.EndsWith("/output/rekt", StringComparison.OrdinalIgnoreCase)
                && Path.GetDirectoryName(Path.GetDirectoryName(fullFacts)) is { Length: > 0 } fromRekt)
                return fromRekt;
            if (posixFacts.EndsWith("/output", StringComparison.OrdinalIgnoreCase)
                && Path.GetDirectoryName(fullFacts) is { Length: > 0 } fromOutput)
                return fromOutput;
        }
        if (!string.IsNullOrWhiteSpace(sourceRoot) && IsCurrentOsAbsolute(sourceRoot))
        {
            for (var dir = TrimTrailingSeparators(Path.GetFullPath(sourceRoot));
                 !string.IsNullOrEmpty(dir);
                 dir = Path.GetDirectoryName(dir))
            {
                if (string.Equals(Path.GetFileName(dir), "source", StringComparison.OrdinalIgnoreCase)
                    && Path.GetDirectoryName(dir) is { Length: > 0 } ws)
                    return ws;
            }
        }
        return null;
    }

    public static string? InferSourceRoot(string factsDirectory)
    {
        if (InferWorkspaceRoot(null, factsDirectory) is not { } workspaceRoot) return null;
        var candidate = Path.Combine(workspaceRoot, "source");
        return Directory.Exists(candidate) ? Path.GetFullPath(candidate) : null;
    }

    public static string FormatSourcePath(string fullPath, string sourceRoot)
    {
        var resolvedSource = PyCompat.Resolve(sourceRoot);
        var resolvedPath = PyCompat.Resolve(fullPath);
        return IsUnderResolved(resolvedPath, resolvedSource)
            ? PyCompat.RelPosix(resolvedPath, resolvedSource)
            : ToPosix(resolvedPath);
    }

    public static string FormatOutputPath(string fullPath, string outputRoot)
    {
        var resolvedOutput = PyCompat.Resolve(outputRoot);
        var resolvedPath = PyCompat.Resolve(fullPath);
        return IsUnderResolved(resolvedPath, resolvedOutput)
            ? PyCompat.RelPosix(resolvedPath, resolvedOutput)
            : ToPosix(resolvedPath);
    }

    public static string FormatDefinitionPath(string fullPath, string sourceRoot, string outputRoot)
    {
        var resolvedSource = PyCompat.Resolve(sourceRoot);
        var resolvedOutput = PyCompat.Resolve(outputRoot);
        var resolvedPath = PyCompat.Resolve(fullPath);
        if (IsUnderResolved(resolvedPath, resolvedSource))
            return PyCompat.RelPosix(resolvedPath, resolvedSource);
        if (IsUnderResolved(resolvedPath, resolvedOutput))
            return OutputPrefix + PyCompat.RelPosix(resolvedPath, resolvedOutput);
        if (InferWorkspaceRoot(resolvedSource, resolvedOutput) is { } workspaceRoot)
        {
            var resolvedWorkspace = Directory.Exists(workspaceRoot) ? PyCompat.Resolve(workspaceRoot) : Path.GetFullPath(workspaceRoot);
            if (IsUnderResolved(resolvedPath, resolvedWorkspace))
                return WorkspacePrefix + PyCompat.RelPosix(resolvedPath, resolvedWorkspace);
        }
        return ToPosix(resolvedPath);
    }

    // Unwraps <source>/.rekt-staging[/<estate>] back to <source> so staged fact extractors resolve evidence relative to source/.
    public static string? UnwrapStagingRoot(string? sourceRoot)
    {
        if (string.IsNullOrWhiteSpace(sourceRoot) || !IsCurrentOsAbsolute(sourceRoot))
            return sourceRoot;
        for (var dir = TrimTrailingSeparators(Path.GetFullPath(sourceRoot));
             !string.IsNullOrEmpty(dir);
             dir = Path.GetDirectoryName(dir))
        {
            if (string.Equals(Path.GetFileName(dir), ".rekt-staging", StringComparison.OrdinalIgnoreCase)
                && Path.GetDirectoryName(dir) is { Length: > 0 } parent)
                return parent;
        }
        return Path.GetFullPath(sourceRoot);
    }

    public static DependencyEvidence? ToPortable(DependencyEvidence? evidence, string sourceRoot, string factsDirectory)
    {
        if (evidence is null) return null;
        var effectiveSource = UnwrapStagingRoot(sourceRoot) ?? sourceRoot;
        var resolved = Resolve(evidence, factsDirectory, evidence.RelativePath, effectiveSource);
        return resolved with
        {
            OriginalSourcePath = IsCurrentOsAbsolute(resolved.OriginalSourcePath) && File.Exists(resolved.OriginalSourcePath)
                ? FormatSourcePath(resolved.OriginalSourcePath, effectiveSource)
                : resolved.OriginalSourcePath,
            ExportPath = IsCurrentOsAbsolute(resolved.ExportPath) && File.Exists(resolved.ExportPath)
                ? FormatOutputPath(resolved.ExportPath, factsDirectory)
                : resolved.ExportPath,
            Definitions = resolved.Definitions.Select(definition =>
                IsCurrentOsAbsolute(definition.Path) && File.Exists(definition.Path)
                    ? definition with { Path = FormatDefinitionPath(definition.Path, effectiveSource, factsDirectory) }
                    : definition).ToList(),
        };
    }

    public static DependencyEvidence Resolve(
        DependencyEvidence evidence, string factsDirectory, string relativePath, string? sourceRoot = null)
    {
        var fullFacts = Path.GetFullPath(factsDirectory);
        var effectiveSource = !string.IsNullOrWhiteSpace(sourceRoot)
            ? UnwrapStagingRoot(sourceRoot)
            : InferSourceRoot(fullFacts);
        var workspaceRoot = InferWorkspaceRoot(effectiveSource, fullFacts);
        return evidence with
        {
            OriginalSourcePath = ResolveOriginalSourcePath(
                evidence.OriginalSourcePath, relativePath, effectiveSource, evidence.OriginalSourceSha256),
            ExportPath = ResolveExportPath(
                evidence.ExportPath, relativePath, fullFacts, evidence.ExportSha256),
            Definitions = (evidence.Definitions ?? []).Select(definition => definition is null
                ? definition!
                : definition with
                {
                    Path = ResolveDefinitionPath(
                        definition.Path, effectiveSource, fullFacts, workspaceRoot, definition.Sha256)
                }).ToList(),
        };
    }

    public static JsonNode? ResolveEvidenceJson(JsonNode? node, string sourceRoot, string relativePath, string outputRoot)
    {
        if (node is not JsonObject obj) return node;
        var cloned = (JsonObject)obj.DeepClone();
        var fullSource = UnwrapStagingRoot(sourceRoot) ?? Path.GetFullPath(sourceRoot);
        var fullOutput = Path.GetFullPath(outputRoot);
        var workspaceRoot = InferWorkspaceRoot(fullSource, fullOutput);
        if (cloned["originalSourcePath"] is JsonValue origVal && origVal.TryGetValue<string>(out var origPath))
        {
            var sha = cloned["originalSourceSha256"] is JsonValue shaVal && shaVal.TryGetValue<string>(out var s) ? s : "";
            cloned["originalSourcePath"] = ResolveOriginalSourcePath(origPath, relativePath, fullSource, sha);
        }
        if (cloned["exportPath"] is JsonValue expVal && expVal.TryGetValue<string>(out var expPath))
        {
            var sha = cloned["exportSha256"] is JsonValue shaVal && shaVal.TryGetValue<string>(out var s) ? s : "";
            cloned["exportPath"] = ResolveExportPath(expPath, relativePath, fullOutput, sha);
        }
        if (cloned["parserLogPath"] is JsonValue logVal && logVal.TryGetValue<string>(out var logPath))
        {
            var sha = cloned["parserLogSha256"] is JsonValue shaVal && shaVal.TryGetValue<string>(out var s) ? s : "";
            cloned["parserLogPath"] = ResolveOutputArtifactPath(logPath, relativePath + ".parse.log", fullOutput, sha);
        }
        if (cloned["definitions"] is JsonArray defs)
        {
            foreach (var item in defs.OfType<JsonObject>())
            {
                if (item["path"] is not JsonValue pathVal || !pathVal.TryGetValue<string>(out var defPath)) continue;
                var sha = item["sha256"] is JsonValue shaVal && shaVal.TryGetValue<string>(out var s) ? s : "";
                item["path"] = ResolveDefinitionPath(defPath, fullSource, fullOutput, workspaceRoot, sha);
            }
        }
        return cloned;
    }

    // Matches a *-deps.json sourcePath against a hash-verified PLATFORM_COPY definition across container, local, and relocated roots.
    public static bool ExportedSourceMatchesDefinition(string? exportedSourcePath, string definitionPath, DependencyEvidence evidence)
    {
        if (string.IsNullOrWhiteSpace(exportedSourcePath)
            || HasTraversalSegment(exportedSourcePath)
            || !IsAnyPlatformAbsolute(exportedSourcePath)
            || !IsCurrentOsAbsolute(definitionPath))
            return false;

        var fullDefinition = Path.GetFullPath(definitionPath);
        var relative = ToPosix(evidence.RelativePath);
        var original = ToPosix(evidence.OriginalSourcePath);
        string? root = relative.Length > 0 && original.EndsWith("/" + relative, PathComparison)
            ? Path.GetFullPath(evidence.OriginalSourcePath[..^(relative.Length + 1)])
            : null;

        const string mount = "/source/";
        if (exportedSourcePath.StartsWith(mount, StringComparison.Ordinal))
        {
            if (root is null) return false;
            var host = Path.GetFullPath(Path.Combine(root, ToOsPath(exportedSourcePath[mount.Length..])));
            return IsUnderLocal(host, root) && SameLocalPath(host, fullDefinition);
        }

        if (IsCurrentOsAbsolute(exportedSourcePath) && SameLocalPath(Path.GetFullPath(exportedSourcePath), fullDefinition))
            return true;

        var exportedPosix = ToPosix(exportedSourcePath);
        if (root is not null && IsUnderLocal(fullDefinition, root))
        {
            var relFromSource = SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(root, fullDefinition));
            var rootName = FileName(root);
            if (!string.IsNullOrEmpty(rootName)
                && exportedPosix.EndsWith("/" + rootName + "/" + relFromSource, StringComparison.OrdinalIgnoreCase))
                return true;
        }
        if (InferWorkspaceRoot(root, null) is { } workspaceRoot && IsUnderLocal(fullDefinition, workspaceRoot))
        {
            var relFromWorkspace = SourcePathHelper.NormalizeRelativePath(Path.GetRelativePath(workspaceRoot, fullDefinition));
            if (exportedPosix.EndsWith("/" + relFromWorkspace, StringComparison.OrdinalIgnoreCase))
                return true;
        }
        return false;
    }

    private static string ResolveOriginalSourcePath(
        string raw, string relativePath, string? sourceRoot, string? expectedSha256)
    {
        if (string.IsNullOrWhiteSpace(raw)) return raw;
        if (!IsAnyPlatformAbsolute(raw))
        {
            if (raw.StartsWith('$') || HasDotSegments(raw) || sourceRoot is null) return raw;
            return Path.GetFullPath(Path.Combine(sourceRoot, ToOsPath(raw)));
        }
        if (IsCurrentOsAbsolute(raw))
        {
            var full = Path.GetFullPath(raw);
            if (File.Exists(full) || (sourceRoot is not null && IsUnderLocal(full, sourceRoot)))
                return full;
        }
        if (sourceRoot is not null && !string.IsNullOrWhiteSpace(relativePath)
            && !HasDotSegments(raw) && !HasDotSegments(relativePath))
        {
            var normalizedRel = ToPosix(relativePath);
            var rootName = FileName(sourceRoot);
            var rawPosix = ToPosix(raw);
            if ((rawPosix.EndsWith("/source/" + normalizedRel, StringComparison.OrdinalIgnoreCase)
                 || (!string.IsNullOrEmpty(rootName)
                     && rawPosix.EndsWith("/" + rootName + "/" + normalizedRel, StringComparison.OrdinalIgnoreCase)))
                && Path.GetFullPath(Path.Combine(sourceRoot, ToOsPath(normalizedRel))) is var candidate
                && Sha256Matches(candidate, expectedSha256))
                return candidate;
        }
        return IsCurrentOsAbsolute(raw) ? Path.GetFullPath(raw) : raw;
    }

    private static string ResolveExportPath(
        string raw, string relativePath, string factsDirectory, string? expectedSha256) =>
        ResolveOutputArtifactPath(raw, ToPosix(relativePath) + "-deps.json", factsDirectory, expectedSha256);

    private static string ResolveOutputArtifactPath(
        string raw, string expectedRelativePosix, string factsDirectory, string? expectedSha256)
    {
        if (string.IsNullOrWhiteSpace(raw)) return raw;
        if (!IsAnyPlatformAbsolute(raw))
        {
            var rel = raw.StartsWith(OutputPrefix, StringComparison.Ordinal) ? raw[OutputPrefix.Length..] : raw;
            if (rel.Length == 0 || rel.StartsWith('$') || HasDotSegments(rel) || IsAnyPlatformAbsolute(rel)) return raw;
            return Path.GetFullPath(Path.Combine(factsDirectory, ToOsPath(rel)));
        }
        if (IsCurrentOsAbsolute(raw))
        {
            var full = Path.GetFullPath(raw);
            if (File.Exists(full) || IsUnderLocal(full, factsDirectory))
                return full;
        }
        if (!HasDotSegments(raw) && !HasDotSegments(expectedRelativePosix))
        {
            var factsName = FileName(factsDirectory);
            var rawPosix = ToPosix(raw);
            if (!string.IsNullOrEmpty(factsName)
                && rawPosix.EndsWith("/" + factsName + "/" + expectedRelativePosix, StringComparison.OrdinalIgnoreCase)
                && Path.GetFullPath(Path.Combine(factsDirectory, ToOsPath(expectedRelativePosix))) is var candidate
                && Sha256Matches(candidate, expectedSha256))
                return candidate;
        }
        return IsCurrentOsAbsolute(raw) ? Path.GetFullPath(raw) : raw;
    }

    private static string ResolveDefinitionPath(
        string raw, string? sourceRoot, string factsDirectory, string? workspaceRoot, string? expectedSha256)
    {
        if (string.IsNullOrWhiteSpace(raw)) return raw;
        if (raw.StartsWith(OutputPrefix, StringComparison.Ordinal))
        {
            var rel = raw[OutputPrefix.Length..];
            if (rel.Length == 0 || rel.StartsWith('$') || HasDotSegments(rel) || IsAnyPlatformAbsolute(rel)) return raw;
            return Path.GetFullPath(Path.Combine(factsDirectory, ToOsPath(rel)));
        }
        if (raw.StartsWith(WorkspacePrefix, StringComparison.Ordinal))
        {
            var rel = raw[WorkspacePrefix.Length..];
            if (rel.Length == 0 || rel.StartsWith('$') || HasDotSegments(rel) || IsAnyPlatformAbsolute(rel) || workspaceRoot is null)
                return raw;
            return Path.GetFullPath(Path.Combine(workspaceRoot, ToOsPath(rel)));
        }
        if (!IsAnyPlatformAbsolute(raw))
        {
            if (raw.StartsWith('$') || HasDotSegments(raw) || sourceRoot is null) return raw;
            return Path.GetFullPath(Path.Combine(sourceRoot, ToOsPath(raw)));
        }
        if (IsCurrentOsAbsolute(raw))
        {
            var full = Path.GetFullPath(raw);
            if (File.Exists(full)
                || (sourceRoot is not null && IsUnderLocal(full, sourceRoot))
                || IsUnderLocal(full, factsDirectory))
                return full;
        }
        if (!HasDotSegments(raw) && !string.IsNullOrWhiteSpace(expectedSha256))
        {
            var rawPosix = ToPosix(raw);
            if (sourceRoot is not null && TryRebaseByMarker(rawPosix, "/source/", sourceRoot, expectedSha256, out var rebSource))
                return rebSource;
            if (sourceRoot is not null && FileName(sourceRoot) is { Length: > 0 } srcName
                && TryRebaseByMarker(rawPosix, "/" + srcName + "/", sourceRoot, expectedSha256, out var rebCustomSource))
                return rebCustomSource;
            if (TryRebaseByMarker(rawPosix, "/output/rekt/", factsDirectory, expectedSha256, out var rebRekt))
                return rebRekt;
            if (FileName(factsDirectory) is { Length: > 0 } outName
                && TryRebaseByMarker(rawPosix, "/" + outName + "/", factsDirectory, expectedSha256, out var rebOut))
                return rebOut;
            if (workspaceRoot is not null
                && TryRebaseByMarker(rawPosix, "/contracts/", Path.Combine(workspaceRoot, "contracts"), expectedSha256, out var rebContracts))
                return rebContracts;
        }
        return IsCurrentOsAbsolute(raw) ? Path.GetFullPath(raw) : raw;
    }

    private static bool TryRebaseByMarker(string rawPosix, string marker, string targetRoot, string expectedSha256, out string resolved)
    {
        var idx = rawPosix.LastIndexOf(marker, StringComparison.OrdinalIgnoreCase);
        if (idx >= 0)
        {
            var suffix = rawPosix[(idx + marker.Length)..];
            if (suffix.Length > 0 && !HasDotSegments(suffix) && !IsAnyPlatformAbsolute(suffix))
            {
                var candidate = Path.GetFullPath(Path.Combine(targetRoot, ToOsPath(suffix)));
                if (IsUnderLocal(candidate, targetRoot) && Sha256Matches(candidate, expectedSha256))
                {
                    resolved = candidate;
                    return true;
                }
            }
        }
        resolved = "";
        return false;
    }

    internal static bool Sha256Matches(string path, string? expectedSha256)
    {
        if (string.IsNullOrWhiteSpace(expectedSha256) || !File.Exists(path)) return false;
        try
        {
            var actual = Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(path)));
            return string.Equals(actual, expectedSha256, StringComparison.OrdinalIgnoreCase);
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
            return false;
        }
    }

    private static StringComparison PathComparison =>
        OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal;

    private static bool SameLocalPath(string left, string right)
    {
        if (string.Equals(left, right, PathComparison)) return true;
        return File.Exists(left) && File.Exists(right)
            && string.Equals(PyCompat.Resolve(left), PyCompat.Resolve(right), PathComparison);
    }

    private static bool IsUnderLocal(string candidate, string root)
    {
        var prefix = TrimTrailingSeparators(Path.GetFullPath(root)) + Path.DirectorySeparatorChar;
        return Path.GetFullPath(candidate).StartsWith(prefix, PathComparison);
    }

    private static bool IsUnderResolved(string resolvedPath, string resolvedRoot)
    {
        var rootPosix = ToPosix(resolvedRoot).TrimEnd('/');
        var pathPosix = ToPosix(resolvedPath);
        return pathPosix.StartsWith(rootPosix + "/", PathComparison);
    }

    private static string TrimTrailingSeparators(string path) =>
        Path.TrimEndingDirectorySeparator(path);
}

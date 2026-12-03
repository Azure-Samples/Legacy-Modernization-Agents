namespace CobolToQuarkusMigration.Helpers;

public enum SourceKind
{
    Unknown = 0,
    CobolProgram,
    Copybook,
}

public static class SourceTypeRegistry
{
    // Stored lower-case; comparisons are case-insensitive.
    private static readonly HashSet<string> ProgramExtensions =
        new(StringComparer.OrdinalIgnoreCase) { ".cbl", ".cob" };

    // Db2 DCLGEN members are exported as .dcl and included like any copybook.
    private static readonly HashSet<string> CopybookExtensions =
        new(StringComparer.OrdinalIgnoreCase) { ".cpy", ".dcl" };

    private static readonly HashSet<string> JobExtensions =
        new(StringComparer.OrdinalIgnoreCase) { ".jcl" };

    // Catalogued procedures and INCLUDE members are exported under these, or as plain JCL.
    private static readonly HashSet<string> JclMemberExtensions =
        new(StringComparer.OrdinalIgnoreCase) { ".jcl", ".proc", ".prc", ".inc" };

    public static IReadOnlyCollection<string> KnownProgramExtensions => ProgramExtensions;

    public static IReadOnlyCollection<string> KnownCopybookExtensions => CopybookExtensions;

    public static IEnumerable<string> AllKnownExtensions =>
        ProgramExtensions.Concat(CopybookExtensions);

    public static bool IsCobolProgram(string path) =>
        ProgramExtensions.Contains(Path.GetExtension(path));

    public static bool IsCopybook(string path) =>
        CopybookExtensions.Contains(Path.GetExtension(path));

    public static bool IsJcl(string path) =>
        JobExtensions.Contains(Path.GetExtension(path));

    public static bool IsJclMember(string path) =>
        JclMemberExtensions.Contains(Path.GetExtension(path));

    public static bool IsKnown(string path) =>
        IsCobolProgram(path) || IsCopybook(path);

    public static SourceKind Classify(string path)
    {
        if (IsCobolProgram(path)) return SourceKind.CobolProgram;
        if (IsCopybook(path)) return SourceKind.Copybook;
        return SourceKind.Unknown;
    }

    public static IEnumerable<string> ProgramSearchPatterns =>
        ProgramExtensions.Select(ext => "*" + ext);

    public static IEnumerable<string> CopybookSearchPatterns =>
        CopybookExtensions.Select(ext => "*" + ext);

    // Conventional single-estate copybook folders when a directory tree holds copybooks without programs.
    private static readonly HashSet<string> SharedCopybookFolders = new(StringComparer.OrdinalIgnoreCase)
        { ".root", "cpy", "copy", "copybook", "copybooks", "dcl", "dclgen", "db2", "sql", "inc", "include" };

    public static IEnumerable<string> EnumerateProgramFiles(string root) =>
        EnumerateByPredicate(root, IsCobolProgram);

    public static IEnumerable<string> EnumerateCopybookFiles(string root) =>
        PreferCpyOverDcl(EnumerateByPredicate(root, IsCopybook), root);

    public static bool IsDclgen(string path) =>
        Path.GetExtension(path).Equals(".dcl", StringComparison.OrdinalIgnoreCase);

    // Some estates carry a DCLGEN member as both X.cpy and X.dcl; COPY and INCLUDE resolve to X.cpy
    // within that estate, while independent top-level estates keep their own members.
    public static IEnumerable<string> PreferCpyOverDcl(IEnumerable<string> paths, string? root = null)
    {
        var list = paths.ToList();
        if (list.Count <= 1) return list;

        var multiEstate = IsMultiEstateRoot(root, list);
        var cpyByScope = new Dictionary<string, HashSet<string>>(
            OperatingSystem.IsWindows() ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal);
        foreach (var path in list)
        {
            if (IsDclgen(path)) continue;
            var scope = ResolutionScope(root, path, multiEstate);
            if (!cpyByScope.TryGetValue(scope, out var stems))
                cpyByScope[scope] = stems = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            stems.Add(Path.GetFileNameWithoutExtension(path));
        }

        return list.Where(path => !IsDclgen(path)
            || !cpyByScope.TryGetValue(ResolutionScope(root, path, multiEstate), out var stems)
            || !stems.Contains(Path.GetFileNameWithoutExtension(path)));
    }

    private static bool IsMultiEstateRoot(string? root, List<string> candidates)
    {
        if (string.IsNullOrWhiteSpace(root) || !Directory.Exists(root)) return false;
        var comparer = OperatingSystem.IsWindows() ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal;
        var programGroups = EnumerateProgramFiles(root)
            .Select(path => TopLevelGroup(root, path))
            .Distinct(comparer)
            .Take(2)
            .Count();
        if (programGroups > 1) return true;
        if (programGroups == 1) return false;

        var candidateGroups = candidates
            .Select(path => TopLevelGroup(root, path))
            .Distinct(comparer)
            .ToList();
        return candidateGroups.Count > 1 && candidateGroups.Any(group => !SharedCopybookFolders.Contains(group));
    }

    private static string ResolutionScope(string? root, string path, bool multiEstate) =>
        multiEstate && !string.IsNullOrWhiteSpace(root) ? TopLevelGroup(root, path) : ".all";

    private static string TopLevelGroup(string root, string path)
    {
        var rel = Path.GetRelativePath(root, path);
        var separator = rel.IndexOfAny(['/', '\\']);
        return separator < 0 ? ".root" : rel[..separator];
    }

    public static IEnumerable<string> EnumerateJclFiles(string root) =>
        EnumerateByPredicate(root, IsJcl);

    public static IEnumerable<string> EnumerateJclMemberFiles(string root) =>
        EnumerateByPredicate(root, IsJclMember);

    // Staging, preprocessing and conversion folders hold derived copies of the same
    // programs, so counting them would double the estate. Matches whole segments and
    // both separators, which a substring check on "/.convert-" gets wrong on Windows.
    public static bool IsScratchPath(string path) =>
        path.Split('/', '\\', StringSplitOptions.RemoveEmptyEntries).Any(segment =>
            segment.StartsWith(".convert-", StringComparison.Ordinal)
            || segment.Equals(".rekt-staging", StringComparison.Ordinal)
            || segment.Equals(".preprocessed", StringComparison.Ordinal));

    private static IEnumerable<string> EnumerateByPredicate(string root, Func<string, bool> predicate)
    {
        if (!Directory.Exists(root)) yield break;

        foreach (var path in Directory.EnumerateFiles(root, "*", SearchOption.AllDirectories))
        {
            // Relative to root, so a repository that itself sits under one of these
            // names does not exclude its own estate.
            if (IsScratchPath(Path.GetRelativePath(root, path))) continue;

            if (predicate(path)) yield return path;
        }
    }
}

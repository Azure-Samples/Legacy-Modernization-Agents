// Finds the repository root the CLI and the portal read and write under (source/, output/, Data/,
// Logs/, Config/).
//
// On the host the binaries live inside the checkout, so walking up to doctor.sh finds it. The
// portal image holds only the published binaries (/app/cli, /app/web) and no doctor.sh, so there
// REPO_ROOT names the folder the host directories are mounted under. Every caller uses this one
// rule so two components of the same run cannot disagree about where the estate is.

namespace CobolToQuarkusMigration.Helpers;

public static class RepositoryRootLocator
{
    public const string Variable = "REPO_ROOT";
    public const string Marker = "doctor.sh";

    /// <summary>REPO_ROOT when it names an existing directory, otherwise null.</summary>
    public static string? Configured()
    {
        var configured = Environment.GetEnvironmentVariable(Variable);
        return !string.IsNullOrWhiteSpace(configured) && Directory.Exists(configured)
            ? Path.GetFullPath(configured)
            : null;
    }

    /// <summary>The nearest folder at or above <paramref name="start"/> that holds doctor.sh.</summary>
    public static string? FindMarker(string? start)
    {
        if (string.IsNullOrWhiteSpace(start)) return null;
        var dir = new DirectoryInfo(Path.GetFullPath(start));
        while (dir != null && !File.Exists(Path.Join(dir.FullName, Marker)))
            dir = dir.Parent;
        return dir?.FullName;
    }

    /// <summary>
    /// REPO_ROOT if it exists; otherwise the doctor.sh folder above the first start point that has
    /// one. Without start points: the binaries' folder, then the current directory. Null when none.
    /// </summary>
    public static string? Find(params string?[] startPoints)
    {
        if (Configured() is { } configured) return configured;
        var starts = startPoints.Length > 0
            ? startPoints
            : [AppContext.BaseDirectory, Directory.GetCurrentDirectory()];
        foreach (var start in starts)
            if (FindMarker(start) is { } root) return root;
        return null;
    }

    /// <summary>
    /// REPO_ROOT if it exists, otherwise the current directory. For callers that have always
    /// treated the working directory as the repository (doctor.sh and the portal start the CLI there).
    /// </summary>
    public static string ConfiguredOrCurrentDirectory() => Configured() ?? Directory.GetCurrentDirectory();
}

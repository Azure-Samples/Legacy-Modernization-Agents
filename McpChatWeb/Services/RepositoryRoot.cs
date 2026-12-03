// Finds the repository the portal is reporting on.
//
// The portal does not have to run from inside the estate it describes — it is routinely started
// from a separate checkout with REPO_ROOT pointing at the repository that holds source/ and
// output/. Most readers honour that. Several endpoints instead resolved their files relative to
// the portal's own content root, so they looked for the estate's output inside the portal's
// directory and reported it missing — a report that had just been generated, said not to exist.
//
// One definition, so the answer cannot differ between two parts of the same page. It is the
// CLI's RepositoryRootLocator, so the portal and the runs it starts agree as well.

using CobolToQuarkusMigration.Helpers;

namespace McpChatWeb.Services;

public static class RepositoryRoot
{
    public const string Variable = RepositoryRootLocator.Variable;

    /// <summary>
    /// The repository root: the configured one when it exists, otherwise the nearest ancestor of
    /// <paramref name="startFrom"/> (by default the binaries' folder, then the current directory)
    /// that contains doctor.sh, otherwise where the search started.
    /// </summary>
    public static string Resolve(string? startFrom = null)
    {
        if (string.IsNullOrWhiteSpace(startFrom))
            return RepositoryRootLocator.Find() ?? Directory.GetCurrentDirectory();
        return RepositoryRootLocator.Find(startFrom) ?? startFrom;
    }

    /// <summary>A path inside the repository, wherever the portal happens to be running from.</summary>
    public static string PathTo(string? startFrom, params string[] segments) =>
        Path.GetFullPath(Path.Join(new[] { Resolve(startFrom) }.Concat(segments).ToArray()));
}

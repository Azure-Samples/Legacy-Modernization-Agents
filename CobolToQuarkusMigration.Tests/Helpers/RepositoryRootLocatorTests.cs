using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

// The portal image holds only published binaries and no doctor.sh, so components that found the
// repository by walking up to doctor.sh lost output/rekt there. REPO_ROOT must win everywhere.
[Collection("EnvironmentSensitive")]
public sealed class RepositoryRootLocatorTests : IDisposable
{
    private readonly string? _original = Environment.GetEnvironmentVariable(RepositoryRootLocator.Variable);
    private readonly string _checkout = Path.Join(Path.GetTempPath(), "repo-root-locator-" + Guid.NewGuid().ToString("N"));
    private readonly string _mounted = Path.Join(Path.GetTempPath(), "repo-root-mounted-" + Guid.NewGuid().ToString("N"));

    public RepositoryRootLocatorTests()
    {
        Directory.CreateDirectory(Path.Join(_checkout, "bin", "Debug"));
        File.WriteAllText(Path.Join(_checkout, RepositoryRootLocator.Marker), "#!/bin/bash\n");
        Directory.CreateDirectory(_mounted);
    }

    public void Dispose()
    {
        Environment.SetEnvironmentVariable(RepositoryRootLocator.Variable, _original);
        try { Directory.Delete(_checkout, recursive: true); } catch (IOException) { }
        try { Directory.Delete(_mounted, recursive: true); } catch (IOException) { }
    }

    [Fact]
    public void AnExistingRepoRootWinsOverTheMarkerWalk()
    {
        Environment.SetEnvironmentVariable(RepositoryRootLocator.Variable, _mounted);

        RepositoryRootLocator.Find(Path.Join(_checkout, "bin", "Debug")).Should().Be(Path.GetFullPath(_mounted));
        RepositoryRootLocator.ConfiguredOrCurrentDirectory().Should().Be(Path.GetFullPath(_mounted));
        RektPromptInjector.ResolveRepositoryRoot(null)!.FullName.Should().Be(Path.GetFullPath(_mounted));
    }

    [Fact]
    public void AMissingRepoRootFallsBackToTheNearestDoctorScript()
    {
        Environment.SetEnvironmentVariable(RepositoryRootLocator.Variable, Path.Join(_mounted, "no-such-folder"));

        RepositoryRootLocator.Find(Path.Join(_checkout, "bin", "Debug")).Should().Be(Path.GetFullPath(_checkout));
    }

    [Fact]
    public void WithoutStartPointsTheCheckoutAboveTheBinariesIsFound()
    {
        Environment.SetEnvironmentVariable(RepositoryRootLocator.Variable, null);

        var root = RepositoryRootLocator.Find();

        root.Should().NotBeNull();
        File.Exists(Path.Join(root, RepositoryRootLocator.Marker)).Should().BeTrue();
        Path.GetFullPath(AppContext.BaseDirectory).Should().StartWith(root);
    }

    [Fact]
    public void WithNothingToFindTheCallerKeepsItsOwnFallback()
    {
        Environment.SetEnvironmentVariable(RepositoryRootLocator.Variable, null);

        RepositoryRootLocator.Find(_mounted).Should().BeNull();
        RepositoryRootLocator.ConfiguredOrCurrentDirectory().Should().Be(Directory.GetCurrentDirectory());
    }
}

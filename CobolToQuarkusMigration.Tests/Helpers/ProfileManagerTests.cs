using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class ProfileManagerTests : IDisposable
{
    private readonly string _dir = Path.Combine(Path.GetTempPath(), "profile-manager-" + Guid.NewGuid().ToString("N"));

    public ProfileManagerTests() => Directory.CreateDirectory(_dir);

    public void Dispose() => Directory.Delete(_dir, recursive: true);

    private string WriteConfig(string json)
    {
        var path = Path.Combine(_dir, "profiles.json");
        File.WriteAllText(path, json);
        return path;
    }

    [Fact]
    public async Task MissingConfigFile_FallsBackToSingleDefaultProfile()
    {
        var manager = new ProfileManager(Path.Combine(_dir, "absent.json"));

        var profile = await manager.GetDefaultProfileAsync();
        var all = await manager.GetAllProfilesAsync();

        profile.Id.Should().Be("default");
        all.Should().ContainSingle().Which.Id.Should().Be("default");
        (await manager.GetProfileAsync("quarkus")).Should().BeNull();
    }

    [Fact]
    public async Task DefaultProfile_UsesConfiguredDefaultId_WithCaseInsensitivePropertyNames()
    {
        var path = WriteConfig("""
            {
              "defaultProfileId": "java",
              "profiles": [
                { "id": "dotnet", "name": ".NET", "language": "C#", "features": ["a"] },
                { "id": "java", "name": "Java", "language": "Java", "namingConvention": { "namespaceBase": "com.x" } }
              ]
            }
            """);
        var manager = new ProfileManager(path);

        var profile = await manager.GetDefaultProfileAsync();

        profile.Id.Should().Be("java");
        profile.NamingConvention.NamespaceBase.Should().Be("com.x");
        (await manager.GetProfileAsync("dotnet")).Should().NotBeNull()
            .And.Subject.As<GenerationProfile>().Features.Should().Equal("a");
    }

    [Fact]
    public async Task DefaultProfile_FallsBackToFirstProfile_WhenConfiguredIdIsUnknown()
    {
        var path = WriteConfig("""
            { "defaultProfileId": "gone", "profiles": [ { "id": "first" }, { "id": "second" } ] }
            """);

        var profile = await new ProfileManager(path).GetDefaultProfileAsync();

        profile.Id.Should().Be("first");
    }

    [Fact]
    public async Task EmptyProfileList_YieldsPlaceholderDefault_AndUnknownIdIsNull()
    {
        var manager = new ProfileManager(WriteConfig("""{ "profiles": [] }"""));

        (await manager.GetDefaultProfileAsync()).Id.Should().Be("default");
        (await manager.GetProfileAsync("missing")).Should().BeNull();
    }

    [Fact]
    public async Task MalformedConfig_Throws_InsteadOfSilentlyUsingDefaults()
    {
        var manager = new ProfileManager(WriteConfig("{ not json"));

        var act = async () => await manager.GetAllProfilesAsync();

        await act.Should().ThrowAsync<System.Text.Json.JsonException>();
    }
}

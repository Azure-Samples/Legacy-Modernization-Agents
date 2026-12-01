using Xunit;

namespace CobolToQuarkusMigration.Tests.Fixtures;

// Process-wide environment variables, Environment.ExitCode and SqliteConnection.ClearAllPools
// cannot overlap with parallel test collections without leaking state or disposing pooled handles.
[CollectionDefinition(Name, DisableParallelization = true)]
public sealed class EnvironmentSensitiveCollection
{
    public const string Name = "EnvironmentSensitive";
}

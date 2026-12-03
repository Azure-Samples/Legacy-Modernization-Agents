using System.Text.Json;
using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class CicsRuntimeServicesTests
{
    private static RuntimeImplementationRequirement Cics(string program, string operation, string kind) =>
        new(program, "EXEC_CICS", operation,
            JsonSerializer.SerializeToElement(new { resourceBindings = new[] { new { kind, name = "Q" } } }));

    // Only the program's own statements count: a callee's TS queue is reached through its interface.
    [Fact]
    public void ServicesComeFromTheProgramsOwnResourceBindings()
    {
        var requirements = new[]
        {
            Cics("app/cbl/main.cbl", "WRITEQ", "CICS_TDQUEUE"),
            Cics("app\\cbl\\MAIN.cbl", "GET", "CICS_COUNTER"),
            Cics("CALLEE.cbl", "WRITEQ", "CICS_TSQUEUE"),
            Cics("app/cbl/main.cbl", "LINK", "CICS_PROGRAM"),
        };

        CicsRuntimeServices.Required(requirements, "app/cbl/main.cbl")
            .Should().Equal(CicsRuntimeService.TdQueue, CicsRuntimeService.Counter);
    }

    [Theory]
    [InlineData("Java", "int write(String queue, String record)", "getResp()")]
    [InlineData("C#", "int Write(string queue, string record)", "Resp")]
    public void ThePromptNamesTheGeneratedTypesAndForbidsOtherClients(string language, string signature, string resp)
    {
        var prompt = CicsRuntimeServices.PromptBlock([CicsRuntimeService.TsQueue], language);

        prompt.Should().Contain("ICicsTsQueueService").And.Contain(signature)
            .And.Contain("Do NOT use Redis").And.Contain($"store its {resp}")
            .And.NotContain("ICicsCounterService").And.NotContain("{{");
        CicsRuntimeServices.PromptBlock([], language).Should().BeEmpty();
    }
}

using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

// The shared-copybook rule told every file "do NOT define these types, reference them from the
// shared namespace" and told no file to define them. Each still needed the type to compile, so
// each defined it: seven files declared Orddatai. The instruction was not disobeyed, it was
// unsatisfiable. A copybook is converted in its own right, so an owner already exists and only
// has to be named.
public sealed class CopybookOwnershipRegistryTests : IDisposable
{
    private readonly string _root = Path.Join(
        Path.GetTempPath(), "copybook-owner-" + Guid.NewGuid().ToString("N"));

    public CopybookOwnershipRegistryTests() => Directory.CreateDirectory(_root);

    public void Dispose()
    {
        try { Directory.Delete(_root, recursive: true); }
        catch (IOException ex) { Console.Error.WriteLine($"Could not remove {_root}: {ex.Message}"); }
    }

    private void Program(string name, params string[] copies) =>
        File.WriteAllText(Path.Join(_root, name + ".cbl"),
            "       IDENTIFICATION DIVISION.\n"
            + string.Join("\n", copies.Select(c => $"       COPY {c}.")));

    private void Copybook(string name, params string[] copies) =>
        File.WriteAllText(Path.Join(_root, name + ".cpy"),
            "       01 REC.\n" + string.Join("\n", copies.Select(c => $"       COPY {c}.")));

    private CopybookOwnershipRegistry Build() => CopybookOwnershipRegistry.Build(_root);

    [Fact]
    public void ACopybookOwnsTheTypeBuiltFromIt()
    {
        Program("ORDER", "CUSTREC");
        Copybook("CUSTREC");

        var ownership = Build().Ownerships.Should().ContainSingle().Subject;

        ownership.Copybook.Should().Be("CUSTREC");
        ownership.TypeName.Should().Be("Custrec");
        ownership.OwnedBy.Should().Be("CUSTREC");
        ownership.UsedBy.Should().BeEquivalentTo("ORDER");
    }

    // Converted apart, a Java owner wrote private fields with getters while its users assigned the
    // fields; hundreds of "has private access" errors. Owner and users get the same access rule.
    [Fact]
    public void OwnerAndUsersAreToldTheSameMemberAccess()
    {
        Copybook("ORDDATAI");
        Program("ORDDA11", "ORDDATAI");
        var registry = Build();

        foreach (var file in new[] { "ORDDATAI", "ORDDA11" })
        {
            registry.ToPromptBlock(file, "Java").Should().Contain("getOrderTotal()").And.Contain("never reads or assigns the field");
            registry.ToPromptBlock(file, "C#").Should().Contain("public property with get and set");
        }
    }

    // Converted apart, an owner gave its type only a private constructor and a factory while a user
    // wrote `new Type()` for its working-storage copy; the build never compiled. Both are told the
    // type has a public no-argument constructor.
    [Fact]
    public void OwnerAndUsersAreToldTheTypeHasAPublicNoArgumentConstructor()
    {
        Copybook("CONDTOK");
        Program("CALLER", "CONDTOK");
        var registry = Build();

        foreach (var file in new[] { "CONDTOK", "CALLER" })
            foreach (var language in new[] { "Java", "C#" })
                registry.ToPromptBlock(file, language).Should().Contain("public no-argument constructor")
                    .And.Contain("new <Type>()");
    }

    // The exact failure measured on the estate: ORDDATAI was declared by its own converted file
    // and by eight others that copy it.
    [Fact]
    public void EveryUserIsToldToReferenceAndOnlyTheOwnerToDeclare()
    {
        string[] users = ["ORDDA11", "ORDDA12", "ORDDA23"];

        Copybook("ORDDATAI");
        foreach (var user in users) Program(user, "ORDDATAI");

        var registry = Build();

        registry.ToPromptBlock("ORDDATAI", "C#")
            .Should().Contain("You are the only file that declares it");

        users.Select(user => registry.ToPromptBlock(user, "C#")).Should().AllSatisfy(block =>
        {
            block.Should().Contain("do NOT declare them");
            block.Should().Contain("declared by the conversion of ORDDATAI");
            block.Should().NotContain("You are the only file that declares it");
        });
    }

    // A copybook copied by another copybook produces a file that would declare the type again.
    [Fact]
    public void ACopybookCopyingAnotherIsAlsoToldToReference()
    {
        Copybook("INNER");
        Copybook("OUTER", "INNER");

        var block = Build().ToPromptBlock("OUTER", "C#");

        block.Should().Contain("Inner");
        block.Should().Contain("do NOT declare them");
    }

    // Naming an arbitrary user as owner would put a layout nobody can see into a type everybody
    // depends on. An absent copybook has no owner to name.
    [Fact]
    public void AMissingCopybookGetsNoOwner()
    {
        Program("ORDER", "ABSENT");

        Build().Ownerships.Should().BeEmpty();
    }

    [Fact]
    public void AFileInvolvedWithNoCopybooksGetsNoBlock()
    {
        Program("LONE");
        Copybook("UNUSED");

        Build().ToPromptBlock("LONE", "C#").Should().BeEmpty();
    }

    [Fact]
    public void ACopybookIsToldToDeclareNothingBeyondItsOwnTypes()
    {
        // RPTI310: six lines of condition names came back as 1300 lines of other programs' services.
        Copybook("RPTI310");
        Program("ORDDA23", "RPTI310");

        Build().ToPromptBlock("RPTI310", "C#").Should().Contain("THIS FILE IS A COPYBOOK");
        Build().ToPromptBlock("ORDDA23", "C#").Should().NotContain("THIS FILE IS A COPYBOOK");
    }

    [Fact]
    public void ACopybookNobodyIncludesStillGetsTheScopeRule()
    {
        Copybook("ORPHAN");

        Build().ToPromptBlock("ORPHAN", "C#").Should().Contain("THIS FILE IS A COPYBOOK");
    }

    [Fact]
    public void ACommentedOutCopyDoesNotCreateAUser()
    {
        File.WriteAllText(Path.Join(_root, "QUIET.cbl"),
            "       IDENTIFICATION DIVISION.\n      * COPY GHOST.\n           INITIALIZE WS-COPY GHOST.\n");
        Copybook("GHOST");

        Build().Ownerships.Should().BeEmpty();
    }

    [Fact]
    public void ACopybookIsNotItsOwnUser()
    {
        Copybook("SELFISH", "SELFISH");

        Build().Ownerships.Should().BeEmpty();
    }

    [Fact]
    public void TheOwnerIsToldTheSharedNamespace()
    {
        Program("ORDER", "CUSTREC");
        Copybook("CUSTREC");

        Build().ToPromptBlock("CUSTREC", "C#")
            .Should().Contain(ConversionNamespacePolicy.ForSharedTypes("C#"));
    }

    [Fact]
    public void ExactlyOneFileIsToldItOwnsEachType()
    {
        Copybook("SHARED");
        foreach (var user in new[] { "A", "B", "C" }) Program(user, "SHARED");

        var registry = Build();
        var owners = new[] { "SHARED", "A", "B", "C" }
            .Where(f => registry.ToPromptBlock(f, "C#").Contains("You are the only file that declares it"))
            .ToList();

        owners.Should().ContainSingle().Which.Should().Be("SHARED");
    }

    [Theory]
    [InlineData("ORDDATAI", "Orddatai")]
    [InlineData("CUSTOMER-DATA", "CustomerData")]
    [InlineData("ERR_CODES", "ErrCodes")]
    public void TheTypeNameIsDerivedNotInvented(string copybook, string expected)
    {
        Program("ORDER", copybook);
        Copybook(copybook);

        Build().Ownerships.Single().TypeName.Should().Be(expected);
    }

    // The usual CICS layout: INQACCS.cbl copies its own commarea, INQACCS.cpy. Keying files by
    // stem alone threw on the duplicate, and no file in the estate got ownership facts.
    [Fact]
    public void AProgramAndACopybookSharingAStemAreTwoFiles()
    {
        Copybook("INQACCS");
        Program("INQACCS", "INQACCS");
        Program("ORDER01", "INQACCS");

        var registry = Build();

        var ownership = registry.Ownerships.Should().ContainSingle().Subject;
        ownership.UsedBy.Should().BeEquivalentTo("INQACCS", "ORDER01");
        registry.ToPromptBlock("INQACCS.cpy", "C#")
            .Should().Contain("You are the only file that declares it")
            .And.Contain("THIS FILE IS A COPYBOOK");
    }

    [Fact]
    public void AProgramNamedAfterItsCopybookReferencesTheTypeRatherThanOwningIt()
    {
        Copybook("INQACCS");
        Program("INQACCS", "INQACCS");

        var block = Build().ToPromptBlock("INQACCS.cbl", "C#");

        block.Should().NotContain("You are the only file that declares it");
        block.Should().NotContain("THIS FILE IS A COPYBOOK");
        block.Should().Contain("Inqaccs — declared by the conversion of INQACCS");
    }

    // INQTRANL.cbl copies INQTRANL.cpy. Its C# conversion named the PROCTRAN entity Inqtranl,
    // which hid the shared commarea type and left 36 compile errors in one file.
    [Fact]
    public void AProgramSharingACopybooksNameMustReferenceThatName()
    {
        Program("INQTRANL", "INQTRANL");
        Copybook("INQTRANL");

        Build().ReferencedTypeNames("INQTRANL.cbl").Should().Equal("Inqtranl");
        Build().ReferencedTypeNames("INQTRANL.cpy").Should().BeEmpty();
    }

    [Theory]
    [InlineData("namespace Modernized.BankOfZ;\npublic class Inqtranl\n{\n}")]
    [InlineData("namespace Modernized.BankOfZ;\npublic class InqtranlService\n{\n    private sealed record Inqtranl(string Id);\n}")]
    [InlineData("package modernized.bankofz;\n@Entity\npublic final class Inqtranl {\n}")]
    [InlineData("package modernized.bankofz;\npublic class InqtranlService {\n    static final class Inqtranl {}\n}")]
    public void AnyDeclarationUnderASharedNameHidesTheSharedType(string code) =>
        CopybookOwnershipRegistry.ShadowedSharedTypes(code, ["Inqtranl", "Custrec"]).Should().Equal("Inqtranl");

    [Fact]
    public void UsingTheSharedTypeOrMentioningItIsNotShadowing()
    {
        const string code = "namespace Modernized.BankOfZ;\nusing Modernized.Shared;\n"
            + "// class Inqtranl comes from the copybook\npublic class ProctranEntity\n{\n"
            + "    public Inqtranl Commarea { get; } = new();\n    string Note = \"class Inqtranl\";\n}";

        CopybookOwnershipRegistry.ShadowedSharedTypes(code, ["Inqtranl"]).Should().BeEmpty();
    }
}

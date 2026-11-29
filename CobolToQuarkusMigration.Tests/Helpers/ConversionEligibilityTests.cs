using CobolToQuarkusMigration.Helpers;
using CobolToQuarkusMigration.Models;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class ConversionEligibilityTests
{
    [Theory]
    [InlineData("strict")]
    [InlineData("draft")]
    [InlineData("partial")]
    public void ValidateMode_AcceptsSupportedModes(string mode)
    {
        ConversionEligibility.ValidateMode(mode).Should().Be(mode);
    }

    [Theory]
    [InlineData("")]
    [InlineData("Strict")]
    [InlineData("lenient")]
    public void ValidateMode_RejectsUnknownModes(string mode)
    {
        var act = () => ConversionEligibility.ValidateMode(mode);
        act.Should().Throw<ArgumentException>();
    }

    [Fact]
    public void Select_PartialMode_RefusesWholeProgramSelection()
    {
        var settings = new ConversionSettings { DependencyMode = "partial" };

        var act = () => ConversionEligibility.Select(new List<CobolFile>(), "src", "facts", "out", settings, null);

        act.Should().Throw<InvalidDataException>().WithMessage("*partial-tree process*");
    }

    [Fact]
    public void Select_DraftMode_RefusesNonEmptyOutputDirectory()
    {
        var output = Path.Combine(Path.GetTempPath(), "elig-" + Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(output);
        File.WriteAllText(Path.Combine(output, "Old.java"), "class Old {}");
        try
        {
            var settings = new ConversionSettings { DependencyMode = "draft" };

            var act = () => ConversionEligibility.Select(new List<CobolFile>(), output, output, output, settings, null);

            act.Should().Throw<InvalidDataException>().WithMessage("*fresh empty output directory*");
        }
        finally
        {
            Directory.Delete(output, true);
        }
    }
}

using CobolToQuarkusMigration.Helpers;
using FluentAssertions;
using Xunit;

namespace CobolToQuarkusMigration.Tests.Helpers;

public sealed class BmsReaderTests : IDisposable
{
    private readonly string _root = Path.Join(
        Path.GetTempPath(), "bms-reader-" + Guid.NewGuid().ToString("N"));

    public BmsReaderTests() => Directory.CreateDirectory(_root);

    public void Dispose()
    {
        if (Directory.Exists(_root)) Directory.Delete(_root, recursive: true);
    }

    private const string TwoMapSource =
        "* CUSTOMER MAPSET\n" +
        "CUSTSET  DFHMSD TYPE=&SYSPARM,MODE=INOUT,LANG=COBOL\n" +
        "CUSTMAP  DFHMDI SIZE=(24,80),LINE=1\n" +
        "TITLE    DFHMDF POS=(1,28),LENGTH=20,ATTRB=(ASKIP,BRT),INITIAL='CUSTOMER, INQUIRY'\n" +
        "CUSTID   DFHMDF POS=(3,10),LENGTH=6,ATTRB=(UNPROT,NUM),JUSTIFY=(RIGHT,ZERO),COLOR=RED\n" +
        "* DROPPED DFHMDF POS=(9,9),LENGTH=1\n" +
        "LISTMAP  DFHMDI SIZE=(12,40)\n" +
        "ROW1     DFHMDF POS=(2,1),LENGTH=30\n" +
        "         DFHMSD TYPE=FINAL\n";

    [Fact]
    public void Parse_ReturnsNull_WhenContentIsNotBms()
    {
        BmsReader.Parse("       IDENTIFICATION DIVISION.\n       PROGRAM-ID. FOO.\n", "FOO.cbl")
            .Should().BeNull();
    }

    [Fact]
    public void ParseFile_ReturnsNull_WhenFileIsMissing()
    {
        BmsReader.ParseFile(Path.Join(_root, "missing.bms")).Should().BeNull();
    }

    [Fact]
    public void Parse_AssignsFieldsToTheMapThatPrecedesThem()
    {
        var mapset = BmsReader.Parse(TwoMapSource, "CUSTSET.bms")!;

        mapset.Name.Should().Be("CUSTSET");
        mapset.SourceFile.Should().Be("CUSTSET.bms");
        mapset.Maps.Select(m => m.Name).Should().Equal("CUSTMAP", "LISTMAP");
        mapset.Maps[0].SizeRows.Should().Be(24);
        mapset.Maps[0].SizeCols.Should().Be(80);
        mapset.Maps[0].Fields.Select(f => f.Name).Should().Equal("TITLE", "CUSTID");
        mapset.Maps[1].Fields.Select(f => f.Name).Should().Equal("ROW1");
    }

    [Fact]
    public void Parse_ReadsFieldAttributes_AndKeepsCommasInsideQuotedInitial()
    {
        var map = BmsReader.Parse(TwoMapSource, "CUSTSET.bms")!.Maps[0];

        var title = map.Fields[0];
        title.Row.Should().Be(1);
        title.Col.Should().Be(28);
        title.Length.Should().Be(20);
        title.Attrib.Should().Be("ASKIP,BRT");
        title.Initial.Should().Be("CUSTOMER, INQUIRY");

        var custId = map.Fields[1];
        custId.Justify.Should().Be("RIGHT,ZERO");
        custId.Color.Should().Be("RED");
    }

    [Fact]
    public void Parse_JoinsCommaContinuedMacroLines()
    {
        var source =
            "S1       DFHMSD TYPE=MAP\n" +
            "M1       DFHMDI SIZE=(24,80)\n" +
            "FLD      DFHMDF POS=(5,2),\n" +
            "               LENGTH=8,\n" +
            "               ATTRB=(PROT)\n";

        var field = BmsReader.Parse(source, "S1.bms")!.Maps.Single().Fields.Single();

        field.Name.Should().Be("FLD");
        field.Row.Should().Be(5);
        field.Col.Should().Be(2);
        field.Length.Should().Be(8);
        field.Attrib.Should().Be("PROT");
    }

    [Fact]
    public void Parse_IgnoresFieldsDeclaredBeforeAnyMap()
    {
        var source =
            "S1       DFHMSD TYPE=MAP\n" +
            "ORPHAN   DFHMDF POS=(1,1),LENGTH=4\n" +
            "M1       DFHMDI SIZE=(24,80)\n";

        var mapset = BmsReader.Parse(source, "S1.bms")!;

        mapset.Maps.Single().Fields.Should().BeEmpty();
    }

    [Fact]
    public void ParseFile_ReadsMapsetFromDisk()
    {
        var path = Path.Join(_root, "CUSTSET.bms");
        File.WriteAllText(path, TwoMapSource);

        var mapset = BmsReader.ParseFile(path)!;

        mapset.SourceFile.Should().Be("CUSTSET.bms");
        mapset.Maps.Should().HaveCount(2);
    }

    [Fact]
    public void ToRektContext_EmitsOneSectionPerMapAndPicXForSizedFields()
    {
        var ctx = BmsReader.ToRektContext(BmsReader.Parse(TwoMapSource, "CUSTSET.bms")!);

        ctx.Program.Should().Be("CUSTSET.bms");
        ctx.Sections.Select(s => s.Name).Should().Equal("CUSTMAP", "LISTMAP");
        ctx.DataStructure.Select(d => (d.Name, d.PicClause)).Should().Equal(
            ("TITLE", "PIC X(20)"), ("CUSTID", "PIC X(6)"), ("ROW1", "PIC X(30)"));
    }
}

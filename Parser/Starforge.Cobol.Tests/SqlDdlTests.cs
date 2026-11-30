using System.Text.Json.Nodes;
using FluentAssertions;
using Starforge.Cobol.Native;
using Xunit;

namespace Starforge.Cobol.Tests;

// CREATE TABLE DDL read into the same SqlDeclareTable roots DECLARE TABLE gives.
public sealed class SqlDdlTests
{
    private const string Path = "/estate/ddl/TABLES.sql";

    private static string Slice(string text, JsonObject node)
    {
        var range = node["range"]!;
        return NativeSyntax.Slice(text, (int)range["start"]![0]!, (int)range["start"]![1]!, (int)range["end"]![0]!, (int)range["end"]![1]!)!;
    }

    private static List<string> Columns(JsonObject node) =>
        SqlDdl.Columns(node)!.Select(c => $"{c.Name} {c.Type}{(c.NotNull ? " NOT NULL" : string.Empty)}").ToList();

    [Fact]
    public void SqlFile_ReadsEachCreateTable_WithItsColumnsAndRange()
    {
        var text = string.Join("\n",
            "-- order tables; CREATE TABLE in a comment is not a statement",
            "SET CURRENT SQLID = 'ADMIN';",
            "CREATE TABLESPACE TS1 IN DB1;",
            "CREATE TABLE SHOP.ORDERS",
            "  ( ORDER_ID   INT NOT NULL,",
            "    NOTE       VARCHAR(40) DEFAULT 'a;b',   /* not; the end */",
            "    PLACED     TIMESTAMP NOT NULL WITH DEFAULT,",
            "    AMOUNT     DEC(9, 2),",
            "    CUST_ID    CHAR(08) NOT NULL,",
            "    PRIMARY KEY (ORDER_ID),",
            "    CONSTRAINT FK1 FOREIGN KEY (CUST_ID) REFERENCES SHOP.CUSTOMER (CUST_ID) ON DELETE CASCADE)",
            "  IN DB1.TS1;",
            "CREATE TABLE \"Mixed\" (\"Id\" CHARACTER NOT NULL);",
            "CREATE TABLE COPYOF LIKE SHOP.ORDERS;",
            "CREATE UNIQUE INDEX SHOP.X1 ON SHOP.ORDERS (ORDER_ID);");

        var tables = SqlDdl.Read(Path, text);

        tables.Select(t => (t.Name, t.Line)).Should().Equal(("SHOP.ORDERS", 4), ("\"Mixed\"", 13));
        Columns(tables[0].Node).Should().Equal("ORDER_ID INTEGER NOT NULL", "NOTE VARCHAR(40)", "PLACED TIMESTAMP(6) NOT NULL",
            "AMOUNT DECIMAL(9,2)", "CUST_ID CHAR(8) NOT NULL");
        Columns(tables[1].Node).Should().Equal("\"Id\" CHAR(1) NOT NULL");
        Slice(text, tables[0].Node).Should().StartWith("CREATE TABLE SHOP.ORDERS").And.EndWith("IN DB1.TS1");
        tables[0].Node["range"]!["path"]!.GetValue<string>().Should().Be(System.IO.Path.GetFullPath(Path));
        tables[0].Node["textSha256"]!.GetValue<string>().Should().Be(NativeSyntax.Sha256(Slice(text, tables[0].Node)));
        tables[0].Node["children"]!.AsArray().OfType<JsonObject>().Where(c => c.ContainsKey("node"))
            .Select(c => string.Concat(c["children"]!.AsArray().Select(l => (string)l!["token"]!))).Should().Equal("SHOP.ORDERS");
    }

    [Fact]
    public void JclInstreamData_IsSqlInput_WithTheStepTerminatorAndPlaceholderSchemas()
    {
        var sequence = new string(' ', 72 - "  CREATE TABLE <DBID>.customer".Length) + "00010000";
        var text = string.Join("\n",
            "//DDLJOB  JOB 1,'DDL'",
            "//STEP1   EXEC PGM=IKJEFT01",
            "//SYSTSIN DD *",
            "  RUN PROGRAM(DSNTEP2) PARMS('/SQLTERM(#)')",
            "/*",
            "//SYSIN   DD *",
            "  CREATE TABLE <DBID>.customer" + sequence,
            "   ( id INTEGER NOT NULL, name CHAR(10) ) #",
            "  CREATE TABLE &SCHEMA..policy",
            "/*",
            "//* a JCL comment ends the instream data; the next DD is new input",
            "//SYSIN2  DD *",
            "   ( policyid INT ) #",
            "//STEP2   EXEC PGM=IKJEFT01",
            "//SYSIN   DD DATA,DLM=@@",
            "--#SET TERMINATOR !",
            "/* only @@ ends DLM data */",
            "CREATE TABLE PROD.CLAIM (CLAIMID INT) !",
            "@@",
            "//SYSIN3  DD *",
            "CREATE TABLE PROD.NOTE (NOTEID INT);");

        var tables = SqlDdl.Read(Path, text);

        tables.Select(t => t.Name).Should().Equal("CUSTOMER", "PROD.CLAIM", "PROD.NOTE");
        Columns(tables[0].Node).Should().Equal("ID INTEGER NOT NULL", "NAME CHAR(10)");
        Slice(text, tables[0].Node).Should().StartWith("CREATE TABLE <DBID>.customer").And.Contain("00010000").And.EndWith(")");
    }

    [Fact]
    public void Conflict_IgnoresSpellingButReportsTypeNullabilityAndMissingColumns()
    {
        static JsonObject Table(string ddl) => SqlDdl.Read(Path, ddl).Single().Node;
        var declared = Table("CREATE TABLE T (A INTEGER NOT NULL, B CHAR(2), C DECIMAL(12, 2), D CHAR(4))");

        SqlDdl.Conflict("T", declared, Table("CREATE TABLE T (A INT NOT NULL WITH DEFAULT, B CHAR(02), C DEC(12,2), D CHAR(4))"), Path, 1)
            .Should().BeNull();
        SqlDdl.Conflict("T", declared, Table("CREATE TABLE T (A INT, B CHAR(3), C DECIMAL(12,2), E DATE)"), Path, 7)
            .Should().Be("T: DECLARE TABLE differs from CREATE TABLE at TABLES.sql:7: column A NOT NULL vs nullable; column B CHAR(2) vs CHAR(3); "
                + "column D missing from CREATE TABLE; column E missing from DECLARE TABLE");
    }
}

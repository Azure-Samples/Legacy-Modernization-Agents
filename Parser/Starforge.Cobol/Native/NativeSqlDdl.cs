using System.Globalization;
using System.Text;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using Starforge.Cobol.Exec;

namespace Starforge.Cobol.Native;

// Db2 CREATE TABLE DDL (https://www.ibm.com/docs/en/db2-for-zos/13?topic=statements-create-table) read from .sql/.ddl
// members, SPUFI input or the instream data of a JCL job. Each table becomes the SqlDeclareTable root a DECLARE TABLE
// gives, ranged over the CREATE statement, so the gate checks both the same way.
internal static partial class SqlDdl
{
    internal sealed record Table(string Name, JsonObject Node, int Line);

    internal sealed record Column(string Name, string Type, bool NotNull);

    private static readonly HashSet<string> ConstraintWords = new(StringComparer.Ordinal)
    {
        "CONSTRAINT", "PRIMARY", "FOREIGN", "UNIQUE", "CHECK", "PERIOD",
    };

    // Words that end a column's data type and start its attributes.
    private static readonly HashSet<string> AttributeWords = new(StringComparer.Ordinal)
    {
        "NOT", "NULL", "WITH", "DEFAULT", "GENERATED", "PRIMARY", "UNIQUE", "REFERENCES", "CHECK", "CONSTRAINT", "FOR", "AS",
        "CCSID", "IMPLICITLY", "INLINE", "FIELDPROC", "ROW", "ON",
    };

    public static bool Mentions(string text) => CreateTable().IsMatch(text);

    public static List<Table> Read(string path, string text)
    {
        var lines = LineSpans(text);
        var work = text.ToCharArray();
        var jcl = lines.Any(l => Starts(text, l, "//"));
        var tables = new List<Table>();
        var inputs = jcl ? JclData(text, lines, work) : [(0, text.Length, ';')];
        var cleaned = new string(work);
        foreach (var (start, end, terminator) in inputs)
        {
            Split(cleaned, text, lines, start, end, terminator, tables);
        }

        foreach (var table in tables)
        {
            table.Node["range"]!["path"] = Path.GetFullPath(path);
        }

        return tables;
    }

    // Instream data lines are SQL input; JCL statements and delimiters break it into separate inputs. A step's
    // terminator is ';' unless its DSNTEP2/DSNTIAD parameters name another with SQLTERM(c).
    private static List<(int Start, int End, char Terminator)> JclData(string text, List<(int Start, int End)> lines, char[] work)
    {
        var steps = new List<int>();
        var step = 0;
        foreach (var line in lines)
        {
            if (ExecStatement().IsMatch(Text(text, line)))
            {
                step++;
            }

            steps.Add(step);
        }

        var terminators = new Dictionary<int, char>();
        for (var i = 0; i < lines.Count; i++)
        {
            if (!terminators.ContainsKey(steps[i]) && SqlTerm().Match(Text(text, lines[i])) is { Success: true } term)
            {
                terminators[steps[i]] = term.Groups[1].Value[0];
            }
        }

        var segments = new List<(int, int, char)>();
        string? delimiter = null;
        var open = -1;
        for (var i = 0; i < lines.Count; i++)
        {
            var line = lines[i];
            var content = Text(text, line);
            bool data;
            if (delimiter is not null)
            {
                data = !content.StartsWith(delimiter, StringComparison.Ordinal);
                delimiter = data ? delimiter : null;
            }
            else
            {
                data = !content.StartsWith("//", StringComparison.Ordinal) && !content.StartsWith("/*", StringComparison.Ordinal);
                if (!data && Dlm().Match(content) is { Success: true } dlm)
                {
                    delimiter = dlm.Groups[1].Success ? dlm.Groups[1].Value : dlm.Groups[2].Value;
                }
            }

            // Columns 73-80 of a card are sequence numbers, not SQL.
            for (var k = data ? line.Start + 72 : line.Start; k < line.End; k++)
            {
                work[k] = ' ';
            }

            if (data && open < 0)
            {
                open = i;
            }
            else if (!data && open >= 0)
            {
                segments.Add((lines[open].Start, lines[i - 1].End, terminators.GetValueOrDefault(steps[open], ';')));
                open = -1;
            }
        }

        if (open >= 0)
        {
            segments.Add((lines[open].Start, lines[^1].End, terminators.GetValueOrDefault(steps[open], ';')));
        }

        return segments;
    }

    // Statements end at the terminator outside strings, delimited identifiers and comments; "--#SET TERMINATOR c"
    // changes it for the rest of the input, as DSNTEP2 and SPUFI do.
    private static void Split(string work, string text, List<(int Start, int End)> lines, int start, int end, char terminator, List<Table> tables)
    {
        var statement = start;
        for (var i = start; i < end;)
        {
            var c = work[i];
            if (c is '\'' or '"')
            {
                var close = i + 1;
                while (close < end && !(work[close] == c && (close + 1 >= end || work[close + 1] != c)))
                {
                    close += work[close] == c ? 2 : 1;
                }

                i = close + 1;
                continue;
            }

            if (c == '-' && i + 1 < end && work[i + 1] == '-')
            {
                var eol = work.IndexOf('\n', i);
                eol = eol < 0 || eol > end ? end : eol;
                if (SetTerminator().Match(work[i..eol]) is { Success: true } set)
                {
                    terminator = set.Groups[1].Value[0];
                }

                i = eol;
                continue;
            }

            if (c == '/' && i + 1 < end && work[i + 1] == '*')
            {
                var close = work.IndexOf("*/", i + 2, StringComparison.Ordinal);
                i = close < 0 || close + 2 > end ? end : close + 2;
                continue;
            }

            if (c == terminator)
            {
                Statement(work, text, lines, statement, i, tables);
                statement = i + 1;
            }

            i++;
        }

        Statement(work, text, lines, statement, end, tables);
    }

    private static void Statement(string work, string text, List<(int Start, int End)> lines, int start, int end, List<Table> tables)
    {
        var t = SqlTokenizer.Tokenize(work, start, end, [], out var unterminated);
        if (unterminated >= 0 || t.Count < 4 || !t[0].Is("CREATE"))
        {
            return;
        }

        var k = 1;
        if (t[k].Is("GLOBAL") && t[k + 1].Is("TEMPORARY"))
        {
            k += 2;
        }

        if (k >= t.Count || !t[k].Is("TABLE"))
        {
            return;
        }

        var first = Schemaless(t, k + 1);
        if (first >= t.Count || !t[first].IsName)
        {
            return;
        }

        var stop = first + 1;
        if (first == k + 1 && stop + 1 < t.Count && t[stop].Kind == SKind.Dot && t[stop + 1].IsName)
        {
            stop += 2;
        }

        if (stop >= t.Count || t[stop].Kind != SKind.LeftParen || Close(t, stop) < 0)
        {
            return;
        }

        JsonNode Leaf(int i) => NativeSyntax.Token(text[t[i].Start..t[i].End]);
        var children = Enumerable.Range(0, first).Select(Leaf)
            .Append(NativeSyntax.Node("SqlTableName", Enumerable.Range(first, stop - first).Select(Leaf)))
            .Concat(Enumerable.Range(stop, t.Count - stop).Select(Leaf));
        var node = NativeSyntax.Node("SqlDeclareTable", children);
        if (Columns(node) is not { Count: > 0 })
        {
            return;
        }

        var (startLine, startColumn) = Position(lines, t[0].Start);
        var (endLine, endColumn) = Position(lines, t[^1].End - 1);
        node["range"] = new JsonObject
        {
            ["path"] = string.Empty,
            ["start"] = new JsonArray(startLine, startColumn),
            ["end"] = new JsonArray(endLine, endColumn),
        };
        node["textSha256"] = NativeSyntax.Sha256(NativeSyntax.Slice(text, startLine, startColumn, endLine, endColumn) ?? string.Empty);
        var name = NativeSql.References(node, null).Where(r => (string?)r["role"] == "declaration").Select(r => (string)r["name"]!).FirstOrDefault();
        if (name is not null)
        {
            tables.Add(new Table(name, node, startLine));
        }
    }

    // An install-time placeholder schema (<NAME> or &NAME..) names no fixed schema, so the table is declared by
    // its own name, as DCLGEN output usually is; the placeholder stays in the tree as plain tokens.
    private static int Schemaless(List<SToken> t, int k)
    {
        bool Op(int i, string text) => i < t.Count && t[i].Kind is SKind.Operator or SKind.Other && t[i].Text == text;
        bool Dot(int i) => i < t.Count && t[i].Kind == SKind.Dot;
        bool Word(int i) => i < t.Count && t[i].Kind == SKind.Word;
        if (Op(k, "<") && Word(k + 1) && Op(k + 2, ">") && Dot(k + 3))
        {
            return k + 4;
        }

        return Op(k, "&") && Word(k + 1) && Dot(k + 2) && Dot(k + 3) ? k + 4 : k;
    }

    private static int Close(List<SToken> t, int open)
    {
        var depth = 0;
        for (var i = open; i < t.Count; i++)
        {
            depth += t[i].Kind switch { SKind.LeftParen => 1, SKind.RightParen => -1, _ => 0 };
            if (depth == 0)
            {
                return i;
            }
        }

        return -1;
    }

    // The column list of a DECLARE TABLE or CREATE TABLE tree: names, data types spelled one way, and nullability.
    internal static List<Column>? Columns(JsonObject node)
    {
        var text = string.Join(' ', NativeSql.Leaves(node));
        var t = SqlTokenizer.Tokenize(text, 0, text.Length, [], out var unterminated);
        var open = t.FindIndex(x => x.Kind == SKind.LeftParen);
        var close = open < 0 || unterminated >= 0 ? -1 : Close(t, open);
        if (close < 0)
        {
            return null;
        }

        var columns = new List<Column>();
        var element = new List<SToken>();
        var depth = 0;
        for (var i = open + 1; i <= close; i++)
        {
            if (depth == 0 && (t[i].Kind == SKind.Comma || i == close))
            {
                if (ColumnOf(element) is { } column)
                {
                    columns.Add(column);
                }

                element.Clear();
                continue;
            }

            depth += t[i].Kind switch { SKind.LeftParen => 1, SKind.RightParen => -1, _ => 0 };
            element.Add(t[i]);
        }

        return columns;
    }

    private static Column? ColumnOf(List<SToken> e)
    {
        if (e.Count < 2 || !e[0].IsName || (e[0].Kind == SKind.Word && ConstraintWords.Contains(e[0].Text)))
        {
            return null;
        }

        var type = new StringBuilder();
        var depth = 0;
        var notNull = false;
        var typed = true;
        for (var i = 1; i < e.Count; i++)
        {
            if (depth == 0 && e[i].Kind == SKind.Word && AttributeWords.Contains(e[i].Text))
            {
                typed = false;
                notNull |= e[i].Is("NOT") && i + 1 < e.Count && e[i + 1].Is("NULL");
            }

            depth += e[i].Kind switch { SKind.LeftParen => 1, SKind.RightParen => -1, _ => 0 };
            if (!typed)
            {
                continue;
            }

            if (e[i].Kind == SKind.Word && i > 1 && e[i - 1].Kind == SKind.Word)
            {
                type.Append(' ');
            }

            type.Append(e[i].Kind == SKind.Number && e[i].Text.All(char.IsAsciiDigit) ? e[i].Text.TrimStart('0') is { Length: > 0 } n ? n : "0" : e[i].Text);
        }

        var name = e[0].Kind == SKind.QuotedId ? "\"" + e[0].Text + "\"" : e[0].Text;
        return new Column(name, CanonicalType(type.ToString()), notNull);
    }

    // Db2 spells one type several ways (INT/INTEGER, DEC/DECIMAL, CHAR/CHAR(1)); DCLGEN writes the long form.
    private static string CanonicalType(string type)
    {
        type = Regex.Replace(type, @"^(CHARACTER|CHAR) VARYING\b", "VARCHAR", RegexOptions.CultureInvariant);
        type = Regex.Replace(type, @"^CHARACTER\b", "CHAR", RegexOptions.CultureInvariant);
        type = Regex.Replace(type, @"^(DEC|NUMERIC|NUM)\b", "DECIMAL", RegexOptions.CultureInvariant);
        type = Regex.Replace(type, @"^DECIMAL\((\d+)\)$", "DECIMAL($1,0)", RegexOptions.CultureInvariant);
        return type switch
        {
            "INT" => "INTEGER",
            "CHAR" => "CHAR(1)",
            "GRAPHIC" => "GRAPHIC(1)",
            "DECIMAL" => "DECIMAL(5,0)",
            "TIMESTAMP" => "TIMESTAMP(6)",
            _ => type,
        };
    }

    // Plain differences between the DECLARE TABLE a program binds to and a CREATE TABLE of the same table, or null.
    internal static string? Conflict(string name, JsonObject declare, JsonObject create, string createPath, int createLine)
    {
        var declared = Columns(declare) ?? [];
        var created = Columns(create) ?? [];
        var differences = new List<string>();
        foreach (var column in declared)
        {
            var other = created.FirstOrDefault(c => c.Name == column.Name);
            if (other is null)
            {
                differences.Add($"column {column.Name} missing from CREATE TABLE");
            }
            else if (other.Type != column.Type)
            {
                differences.Add($"column {column.Name} {column.Type} vs {other.Type}");
            }
            else if (other.NotNull != column.NotNull)
            {
                differences.Add($"column {column.Name} {(column.NotNull ? "NOT NULL" : "nullable")} vs {(other.NotNull ? "NOT NULL" : "nullable")}");
            }
        }

        differences.AddRange(created.Where(c => declared.All(d => d.Name != c.Name)).Select(c => $"column {c.Name} missing from DECLARE TABLE"));
        return differences.Count == 0
            ? null
            : string.Create(CultureInfo.InvariantCulture,
                $"{name}: DECLARE TABLE differs from CREATE TABLE at {Path.GetFileName(createPath)}:{createLine}: {string.Join("; ", differences)}");
    }

    internal static bool SameColumns(JsonObject a, JsonObject b) => (Columns(a) ?? []).SequenceEqual(Columns(b) ?? []);

    private static List<(int Start, int End)> LineSpans(string text)
    {
        var lines = new List<(int, int)>();
        var start = 0;
        while (start <= text.Length)
        {
            var eol = text.IndexOf('\n', start);
            var stop = eol < 0 ? text.Length : eol;
            lines.Add((start, stop > start && text[stop - 1] == '\r' ? stop - 1 : stop));
            if (eol < 0)
            {
                break;
            }

            start = eol + 1;
        }

        return lines;
    }

    private static (int Line, int Column) Position(List<(int Start, int End)> lines, int offset)
    {
        var index = lines.FindLastIndex(l => l.Start <= offset);
        return (index + 1, offset - lines[index].Start + 1);
    }

    private static string Text(string text, (int Start, int End) line) => text[line.Start..line.End];

    private static bool Starts(string text, (int Start, int End) line, string prefix) =>
        Text(text, line).StartsWith(prefix, StringComparison.Ordinal);

    [GeneratedRegex(@"CREATE\s+(GLOBAL\s+TEMPORARY\s+)?TABLE\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex CreateTable();

    [GeneratedRegex(@"^//\S*\s+EXEC\s", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex ExecStatement();

    [GeneratedRegex(@"SQLTERM\((\S)\)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex SqlTerm();

    [GeneratedRegex(@"^//\S*\s+DD\s.*\bDLM=(?:'([^']{2})'|(\S{2}))", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex Dlm();

    [GeneratedRegex(@"^--#SET\s+TERMINATOR\s+(\S)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex SetTerminator();
}

using System.Text;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using Starforge.Cobol.Exec;
using Starforge.Cobol.Lexing;
using Starforge.Cobol.Semantics;
using Starforge.Cobol.Syntax;

namespace Starforge.Cobol.Native;

// The target-port profile fields an SQL relation qualification cites.
internal sealed record SqlProfile(string Path, string Sha256, string Name, string Kind, string? Schema);

// One table declaration from an explicit SQL catalog file (a member no program COPYs or INCLUDEs): a DECLARE TABLE,
// or a CREATE TABLE when Created is set; Line is where the statement starts.
internal sealed record SqlCatalogDeclaration(string Name, JsonObject Node, string Path, string Sha256, bool Created = false, int Line = 0);

internal sealed partial class SqlCatalog
{
    private readonly List<SqlCatalogDeclaration> _declarations;

    private SqlCatalog(List<SqlCatalogDeclaration> declarations) => _declarations = declarations;

    public IReadOnlyList<SqlCatalogDeclaration> Declarations => _declarations;

    // DECLARE TABLE goes through the same front end as programs, so its declarations are Starforge parse trees
    // rooted in the catalog file; a declaration whose range cannot be bound is left out. DDL is read by SqlDdl.
    public static SqlCatalog Load(CobolFrontEnd frontEnd, IEnumerable<string> paths)
    {
        var declarations = new List<SqlCatalogDeclaration>();
        foreach (var path in paths.Select(Path.GetFullPath).Distinct(StringComparer.Ordinal).OrderBy(p => p, StringComparer.Ordinal))
        {
            var sha = NativeSyntax.FileSha256(path);
            var text = Encoding.Latin1.GetString(File.ReadAllBytes(path));
            if (ExecSql().IsMatch(text))
            {
                Declared(frontEnd, path, sha, declarations);
            }

            if (SqlDdl.Mentions(text))
            {
                declarations.AddRange(SqlDdl.Read(path, text).Select(t => new SqlCatalogDeclaration(t.Name, t.Node, path, sha, Created: true, t.Line)));
            }
        }

        return new SqlCatalog(declarations);
    }

    private static void Declared(CobolFrontEnd frontEnd, string path, string sha, List<SqlCatalogDeclaration> declarations)
    {
        var result = frontEnd.Process(path);
        var roots = new SyntaxRoots(result);
        var tokens = result.Tokens;
        for (var i = 0; i < tokens.Count; i++)
        {
            if (tokens[i].Kind != TokenKind.ExecBlock
                || (result.ParsedExecs.TryGetValue(i, out var parsed) ? parsed : ExecParser.Parse(tokens, i)) is not SqlStatement
                {
                    Status: ExecStatus.Parsed, StatementKind: SqlStatementKind.DeclareTable,
                } sql)
            {
                continue;
            }

            var problems = roots.Problems.Count;
            try
            {
                var tree = NativeSql.Tree(roots, tokens.Text(i), tokens[i].Start, sql);
                if (roots.Problems.Count == problems && tree.Declaration is { } node && tree.Declared is { } name)
                {
                    declarations.Add(new SqlCatalogDeclaration(name, node, path, sha));
                }
            }
            catch (NativeSql.Problem)
            {
            }
        }
    }

    [GeneratedRegex(@"EXEC\s+SQL\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)]
    private static partial Regex ExecSql();
}

// EXEC SQL blocks as native EXEC_SQL statements. syntax is the statement's flat token list; semanticSyntax
// structures the same tokens into the relation, cursor, host-variable and function names the SQL parser
// found, and wraps a DECLARE in its declaration node, which is also each binding's definitionSyntax.
internal sealed class NativeSql
{
    private static readonly HashSet<string> Operations = new(StringComparer.Ordinal)
    {
        "DECLARE", "SELECT", "INSERT", "UPDATE", "DELETE", "OPEN", "FETCH", "CLOSE", "COMMIT", "ROLLBACK", "SET",
    };

    // SET forms with a meaning of their own: a host-variable assignment, or a special register
    // (https://www.ibm.com/docs/en/db2-for-zos/13?topic=statements-set). SET CONNECTION and the like stay unsupported.
    private static readonly HashSet<string> SetTargets = new(StringComparer.Ordinal) { "CURRENT", "SCHEMA", "PATH" };

    // Db2 for z/OS built-in functions (https://www.ibm.com/docs/en/db2-for-zos/13?topic=functions-built-in);
    // a call to anything else is a user-defined function this exporter cannot bind.
    private static readonly HashSet<string> Builtins = new(StringComparer.Ordinal)
    {
        "ABS", "AVG", "BIGINT", "CAST", "CEILING", "CHAR", "COALESCE", "CONCAT", "COUNT", "COUNT_BIG", "DATE", "DAY", "DAYS",
        "DEC", "DECIMAL", "DIGITS", "DOUBLE", "FLOAT", "FLOOR", "HEX", "HOUR", "IDENTITY_VAL_LOCAL", "IFNULL", "INT",
        "INTEGER", "LCASE", "LEFT",
        "LENGTH", "LOCATE", "LOWER", "LTRIM", "MAX", "MICROSECOND", "MIN", "MINUTE", "MOD", "MONTH", "NULLIF", "POSITION",
        "POWER", "REAL", "REPEAT", "REPLACE", "RIGHT", "ROUND", "RTRIM", "SECOND", "SIGN", "SMALLINT", "SPACE", "SQRT",
        "STRIP", "SUBSTR", "SUBSTRING", "SUM", "TIME", "TIMESTAMP", "TIMESTAMP_FORMAT", "TO_CHAR", "TO_DATE", "TRIM",
        "TRUNC", "TRUNCATE", "UCASE", "UPPER", "VALUE", "VARCHAR", "VARCHAR_FORMAT", "YEAR",
    };

    // Words a parenthesis may follow without forming a function call.
    private static readonly HashSet<string> Keywords = new(StringComparer.Ordinal)
    {
        "ALL", "AND", "ANY", "AS", "BETWEEN", "BY", "CASE", "ELSE", "EXISTS", "FOR", "FROM", "HAVING", "IN", "INTO", "IS",
        "LIKE", "NOT", "OF", "ON", "OR", "OVER", "SELECT", "SET", "SOME", "THEN", "UNION", "VALUES", "WHEN", "WHERE", "WITH",
    };

    // Db2 catalog relations with no estate data, which the gate does not ask to bind.
    private static readonly HashSet<string> PlatformRelations = new(StringComparer.Ordinal) { "SYSIBM.SYSDUMMY1" };

    private readonly NativeData _data;
    private readonly SqlCatalog _catalog;
    private readonly SqlProfile? _profile;

    public NativeSql(NativeData data, SqlCatalog catalog, SqlProfile? profile)
    {
        _data = data;
        _catalog = catalog;
        _profile = profile;
    }

    internal sealed class Problem(string message) : Exception(message);

    internal sealed record Built(JsonObject Syntax, JsonObject Semantic, JsonObject? Declaration, string? Declared, string Operation, string SourceText, int Start);

    // Every EXEC SQL block of the unit except INCLUDE, data division DECLAREs included.
    public List<JsonObject> Statements(ProgramUnit unit, List<string> diagnostics)
    {
        var tokens = _data.Roots.Tokens;
        var built = new List<(Built Tree, SqlStatement Sql)>();
        foreach (var (index, statement) in _data.ExecBlocks(unit))
        {
            if (statement.Kind is not (ExecKind.Sql or ExecKind.SqlIms))
            {
                continue;
            }

            if (statement is not SqlStatement { Status: ExecStatus.Parsed } sql)
            {
                diagnostics.Add("starforge-unsupported:sql:parse");
                continue;
            }

            if (sql.StatementKind == SqlStatementKind.Include)
            {
                continue;
            }

            try
            {
                built.Add((Tree(_data.Roots, tokens.Text(index), tokens[index].Start, sql), sql));
            }
            catch (Problem problem)
            {
                diagnostics.Add($"starforge-unsupported:sql:{sql.Leading.Split(' ')[0]}:{problem.Message}");
            }
        }

        var declarations = built.Where(b => b.Tree.Declaration is not null && b.Tree.Declared is not null)
            .GroupBy(b => (b.Sql.StatementKind, b.Tree.Declared!))
            .ToDictionary(g => g.Key, g => g.Select(b => b.Tree.Declaration!).ToList());
        var statements = new List<JsonObject>();
        foreach (var (tree, sql) in built)
        {
            try
            {
                statements.Add(Statement(tree, unit, declarations));
            }
            catch (Problem problem)
            {
                diagnostics.Add($"starforge-unsupported:sql:{tree.Operation}:{problem.Message}");
            }
        }

        return statements;
    }

    private JsonObject Statement(Built tree, ProgramUnit unit, Dictionary<(SqlStatementKind, string), List<JsonObject>> declarations)
    {
        var references = References(tree.Semantic, null);
        if (tree.Operation == "DECLARE" && !references.Any(r => (string?)r["role"] == "declaration"))
        {
            throw new Problem("declaration");
        }

        var bindings = new JsonArray();
        var seen = new HashSet<(string, string)>();
        foreach (var reference in references.Where(r => (string?)r["role"] == "reference"))
        {
            var kind = (string)reference["kind"]!;
            var name = (string)reference["name"]!;
            if (seen.Add((kind, name)))
            {
                bindings.Add(Binding(kind, name, unit, declarations));
            }
        }

        var (line, column) = _data.Roots.Position(tree.Start);
        return new JsonObject
        {
            ["kind"] = "EXEC_SQL",
            ["operation"] = tree.Operation,
            ["grammarRule"] = "SqlStatement",
            ["sourceText"] = tree.SourceText,
            ["coordinateSpace"] = "expanded-parser-input",
            ["line"] = line,
            ["column"] = column,
            ["bindingStatus"] = "complete",
            ["runtimeMapping"] = "unverified",
            ["syntax"] = tree.Syntax,
            ["semanticSyntax"] = tree.Semantic,
            ["semanticStatus"] = "complete",
            ["resourceReferences"] = new JsonArray(references.ToArray<JsonNode>()),
            ["resourceBindings"] = bindings,
        };
    }

    private JsonObject Binding(string kind, string name, ProgramUnit unit, Dictionary<(SqlStatementKind, string), List<JsonObject>> declarations)
    {
        var binding = new JsonObject { ["kind"] = kind, ["name"] = name, ["definitionScope"] = "expanded-parser-input" };
        switch (kind)
        {
            case "SQL_HOST_VARIABLE":
            {
                var symbols = _data.DataOf(unit)?.Symbols ?? throw new Problem("data");
                var item = symbols.Resolve(name, null).Item;
                if (item is null || item.Level is 66 or 88)
                {
                    throw new Problem("host-variable:" + name);
                }

                binding["definitionSyntax"] = _data.Entry(item) ?? throw new Problem("host-variable:" + name);
                return binding;
            }

            case "SQL_CURSOR":
                binding["definitionSyntax"] = Single(declarations, SqlStatementKind.DeclareCursor, name)?.DeepClone() ?? throw new Problem("cursor:" + name);
                return binding;
            case "SQL_RELATION":
                return Relation(binding, name, declarations);
            default:
                throw new Problem("reference:" + kind);
        }
    }

    // A relation binds to the program's own DECLARE TABLE, else to an explicit catalog DECLARE TABLE, else to a catalog
    // CREATE TABLE; any may spell it schema-qualified when the schema is the profile's default SQL schema.
    private JsonObject Relation(JsonObject binding, string name, Dictionary<(SqlStatementKind, string), List<JsonObject>> declarations)
    {
        var qualified = _profile?.Schema is { Length: > 0 } schema && !name.Contains('.') ? schema + "." + name : null;
        if (Single(declarations, SqlStatementKind.DeclareTable, name) is { } own)
        {
            binding["definitionSyntax"] = own.DeepClone();
            return Noted(binding, name, qualified, own);
        }

        if (qualified is not null && Single(declarations, SqlStatementKind.DeclareTable, qualified) is { } ownQualified)
        {
            binding["definitionSyntax"] = ownQualified.DeepClone();
            binding["qualification"] = Qualification();
            return Noted(binding, name, qualified, ownQualified);
        }

        var (match, exact) = Catalog(name, qualified, created: false) ?? Catalog(name, qualified, created: true)
            ?? throw new Problem("relation:" + name);
        binding["definitionScope"] = "explicit-sql-catalog";
        binding["definitionSyntax"] = match.Node.DeepClone();
        binding["sourcePath"] = match.Path;
        binding["sourceSha256"] = match.Sha256;
        if (!exact)
        {
            binding["qualification"] = Qualification();
        }

        return match.Created ? binding : Noted(binding, name, qualified, match.Node);
    }

    // The exact name wins over the profile-qualified one. Several members that create the same table with the same
    // columns (a DDL file and the job that runs it) are one table, bound to the first by path.
    private (SqlCatalogDeclaration Match, bool Exact)? Catalog(string name, string? qualified, bool created)
    {
        var pool = _catalog.Declarations.Where(d => d.Created == created).ToList();
        var exact = pool.Where(d => d.Name == name).ToList();
        var matches = exact.Count > 0 || qualified is null ? exact : pool.Where(d => d.Name == qualified).ToList();
        if (matches.Count == 0)
        {
            return null;
        }

        if (matches.Count > 1 && !(created && matches.Skip(1).All(m => SqlDdl.SameColumns(m.Node, matches[0].Node))))
        {
            throw new Problem("relation-ambiguous:" + name);
        }

        return (matches[0], exact.Count > 0);
    }

    // A DECLARE TABLE wins over CREATE TABLE DDL for the same table; where their columns differ the binding says so,
    // without blocking, so the evidence shows which one the conversion used.
    private JsonObject Noted(JsonObject binding, string name, string? qualified, JsonObject declare)
    {
        var declared = References(declare, null).Where(r => (string?)r["role"] == "declaration").Select(r => (string?)r["name"]).FirstOrDefault();
        var conflicts = _catalog.Declarations
            .Where(d => d.Created && (d.Name == name || d.Name == qualified || d.Name == declared))
            .Select(d => SqlDdl.Conflict(name, declare, d.Node, d.Path, d.Line))
            .OfType<string>()
            .Distinct(StringComparer.Ordinal)
            .ToList();
        if (conflicts.Count > 0)
        {
            binding["declarationConflicts"] = new JsonArray(conflicts.Select(c => (JsonNode)JsonValue.Create(c)!).ToArray());
        }

        return binding;
    }

    private JsonObject Qualification() => new()
    {
        ["profileKind"] = _profile!.Kind,
        ["profileName"] = _profile.Name,
        ["sourcePath"] = _profile.Path,
        ["sourceSha256"] = _profile.Sha256,
        ["schema"] = _profile.Schema,
    };

    private static JsonObject? Single(Dictionary<(SqlStatementKind, string), List<JsonObject>> declarations, SqlStatementKind kind, string name) =>
        declarations.TryGetValue((kind, name), out var found)
            ? found.Count == 1 ? found[0] : throw new Problem("declaration-ambiguous:" + name)
            : null;

    // The trees for one parsed SQL statement; block is the EXEC block text starting at expanded offset blockStart.
    internal static Built Tree(SyntaxRoots roots, string block, int blockStart, SqlStatement sql)
    {
        var t = sql.Tokens;
        if (t.Count == 0)
        {
            throw new Problem("tokens");
        }

        var operation = t[0].Kind == SKind.Word ? t[0].Text : string.Empty;
        if (!Operations.Contains(operation))
        {
            throw new Problem("operation");
        }

        if (sql.StatementKind == SqlStatementKind.Set && !(t.Count > 1
                && (t[1].Kind == SKind.Host || t[1].Kind == SKind.LeftParen && t.Count > 2 && t[2].Kind == SKind.Host
                    || t[1].Kind == SKind.Word && SetTargets.Contains(t[1].Text))))
        {
            throw new Problem("set:" + (t.Count > 1 ? t[1].Text : string.Empty));
        }

        string Text(SToken token) => block[token.Start..token.End];
        JsonNode Leaf(int i) => NativeSyntax.Token(Text(t[i]));
        var leaves = Enumerable.Range(0, t.Count).SelectMany(i => Pieces(Text(t[i]), t[i])).Select(NativeSyntax.Token).ToList();
        var tables = new Dictionary<int, int>();
        for (var k = 0; k < sql.TableTokens.Count; k++)
        {
            if (!tables.TryAdd(sql.TableTokens[k].First, sql.TableTokens[k].End))
            {
                throw new Problem("table-span");
            }
        }

        var cursors = CursorTokens(sql, t);
        var declareTable = sql.StatementKind == SqlStatementKind.DeclareTable;
        string? declared = null;
        var body = new List<JsonNode>();
        for (var i = 0; i < t.Count;)
        {
            if (tables.TryGetValue(i, out var end))
            {
                var name = NativeSyntax.Node("SqlTableName", Enumerable.Range(i, end - i).Select(Leaf));
                if (declareTable && i == 1)
                {
                    declared = string.Concat(Enumerable.Range(i, end - i).Select(k => Text(t[k]))).ToUpperInvariant();
                }

                body.Add(name);
                i = end;
                continue;
            }

            if (cursors.Contains(i))
            {
                body.Add(NativeSyntax.Node("SqlCursorName", [Leaf(i)]));
                if (sql.StatementKind == SqlStatementKind.DeclareCursor && i == 1)
                {
                    declared = t[i].Text;
                }

                i++;
                continue;
            }

            if (t[i].Kind == SKind.Host)
            {
                if (i + 1 < t.Count && t[i + 1].Kind == SKind.Dot)
                {
                    throw new Problem("host-variable:" + t[i].Text);
                }

                var pieces = Pieces(Text(t[i]), t[i]);
                body.Add(NativeSyntax.Node("SqlHostVariable", [NativeSyntax.Token(pieces[0])]));
                if (pieces.Count > 1)
                {
                    body.AddRange(pieces.Skip(1).SkipLast(1).Select(NativeSyntax.Token));
                    body.Add(NativeSyntax.Node("SqlIndicatorVariable", [NativeSyntax.Token(pieces[^1])]));
                }

                i++;
                continue;
            }

            if (!declareTable && t[i].Kind == SKind.Word && i + 1 < t.Count && t[i + 1].Kind == SKind.LeftParen)
            {
                if (i > 0 && t[i - 1].Kind == SKind.Dot)
                {
                    throw new Problem("function:" + t[i].Text);
                }

                if (Builtins.Contains(t[i].Text))
                {
                    body.Add(NativeSyntax.Node("SqlBuiltinFunction", [Leaf(i)]));
                    i++;
                    continue;
                }

                if (!Keywords.Contains(t[i].Text))
                {
                    throw new Problem("function:" + t[i].Text);
                }
            }

            body.Add(Leaf(i));
            i++;
        }

        var start = blockStart + t[0].Start;
        var stop = blockStart + t[^1].End;
        var what = "sql:" + operation;
        JsonObject? declaration = null;
        List<JsonNode> semantic = body;
        if (sql.StatementKind is SqlStatementKind.DeclareTable or SqlStatementKind.DeclareCursor)
        {
            if (declared is null)
            {
                throw new Problem("declaration-name");
            }

            var kind = declareTable ? "SqlDeclareTable" : "SqlDeclareCursor";
            declaration = roots.Root(NativeSyntax.Node(kind, body), start, stop, what);
            semantic = [declaration];
        }

        return new Built(
            roots.Root(NativeSyntax.Node("SqlStatement", leaves), start, stop, what),
            roots.Root(NativeSyntax.Node("SqlSyntax", semantic), start, stop, what),
            declaration is null ? null : (JsonObject)declaration.DeepClone(),
            declared,
            operation,
            block[t[0].Start..t[^1].End],
            start);
    }

    // A token's leaves. A host variable with an indicator (:hv:ind or :hv INDICATOR :ind) is one token, split here
    // into the host variable, the INDICATOR keyword and the indicator; a blank inside a name is not exported.
    private static List<string> Pieces(string text, SToken token)
    {
        if (token.Kind != SKind.Host)
        {
            return [text];
        }

        if (token.Indicator is null)
        {
            return text.Any(char.IsWhiteSpace) ? throw new Problem("host-variable:" + token.Text) : [text];
        }

        var at = text.IndexOf(':', 1);
        var pieces = text[..at].Split((char[]?)null, StringSplitOptions.RemoveEmptyEntries).ToList();
        pieces.Add(text[at..]);
        if (pieces.Any(p => p.Any(char.IsWhiteSpace)) || pieces.Count > 3
            || pieces.Count == 3 && !pieces[1].Equals("INDICATOR", StringComparison.OrdinalIgnoreCase))
        {
            throw new Problem("host-variable:" + token.Text);
        }

        return pieces;
    }

    // The token indexes naming a cursor: after DECLARE, OPEN or CLOSE, the FETCH source and WHERE CURRENT OF.
    private static HashSet<int> CursorTokens(SqlStatement sql, IReadOnlyList<SToken> t)
    {
        var found = new HashSet<int>();
        bool Named(int i) => i < t.Count && t[i].IsName && !(i + 1 < t.Count && t[i + 1].Kind == SKind.Dot);
        switch (sql.StatementKind)
        {
            case SqlStatementKind.DeclareCursor or SqlStatementKind.Open or SqlStatementKind.Close:
                if (!Named(1) || t[1].Text != sql.Cursor)
                {
                    throw new Problem("cursor");
                }

                found.Add(1);
                break;
            case SqlStatementKind.Fetch:
            {
                var into = Enumerable.Range(1, t.Count - 1).FirstOrDefault(i => t[i].Is("INTO"), t.Count);
                var at = Enumerable.Range(1, into - 1).Where(i => Named(i) && t[i].Text == sql.Cursor).ToList();
                if (at.Count != 1)
                {
                    throw new Problem("cursor");
                }

                found.Add(at[0]);
                break;
            }
        }

        for (var i = 0; i + 2 < t.Count; i++)
        {
            if (t[i].Is("CURRENT") && t[i + 1].Is("OF"))
            {
                if (!Named(i + 2))
                {
                    throw new Problem("cursor");
                }

                found.Add(i + 2);
            }
        }

        return found;
    }

    // The gate's reference walk: a pre-order visit that stops at the first node naming a resource.
    internal static List<JsonObject> References(JsonObject node, string? parent)
    {
        var kind = (string?)node["node"];
        var resource = kind switch
        {
            "SqlTableName" or "SqlViewName" => "SQL_RELATION",
            "SqlCursorName" => "SQL_CURSOR",
            "SqlHostVariable" or "SqlIndicatorVariable" => "SQL_HOST_VARIABLE",
            "SqlFunctionName" => "SQL_FUNCTION",
            "SqlStatementName" => "SQL_STATEMENT",
            "SqlSequenceName" => "SQL_SEQUENCE",
            _ => null,
        };
        var joined = string.Concat(Leaves(node));
        if (resource == "SQL_RELATION" && parent != "SqlDeclareTable" && PlatformRelations.Contains(joined.ToUpperInvariant()))
        {
            resource = null;
        }

        if (resource is not null)
        {
            var name = joined.StartsWith(':') ? joined[1..] : joined;
            if (!name.Contains('"'))
            {
                name = name.ToUpperInvariant();
            }

            var declaration = parent == "SqlDeclareTable" || (resource == "SQL_CURSOR" && parent == "SqlDeclareCursor");
            return [new JsonObject { ["kind"] = resource, ["name"] = name, ["role"] = declaration ? "declaration" : "reference", ["grammarRule"] = kind }];
        }

        return (node["children"] as JsonArray ?? [])
            .OfType<JsonObject>()
            .Where(child => child.ContainsKey("node"))
            .SelectMany(child => References(child, kind))
            .ToList();
    }

    internal static IEnumerable<string> Leaves(JsonNode? node)
    {
        if (node is not JsonObject obj)
        {
            yield break;
        }

        if (obj["token"] is JsonValue token)
        {
            yield return token.GetValue<string>();
            yield break;
        }

        foreach (var child in obj["children"] as JsonArray ?? [])
        {
            foreach (var leaf in Leaves(child))
            {
                yield return leaf;
            }
        }
    }
}

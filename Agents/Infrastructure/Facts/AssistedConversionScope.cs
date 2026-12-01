using System.Globalization;
using System.Text;

namespace CobolToQuarkusMigration.Agents.Infrastructure.Facts;

// The assisted plan of the current run. The gate accepts exactly the issues the plan listed as
// assumptions for programs it converts; prompts and scaffolds read the same assumptions.
public static class AssistedConversionScope
{
    private sealed record Scope(
        AssistedConversionPlan Plan,
        HashSet<string> Accepted,
        HashSet<string> MutatedCarriedFiles);

    private static readonly AsyncLocal<Scope?> Current = new();

    public static AssistedConversionPlan? Plan => Current.Value?.Plan;

    public static void Set(AssistedConversionPlan plan) => Current.Value = new(plan,
        plan.Programs.Where(p => AssistedLabels.Converts(p.Label)).SelectMany(p => p.AcceptedIssues)
            .ToHashSet(StringComparer.Ordinal),
        new HashSet<string>(StringComparer.Ordinal));

    public static void Clear() => Current.Value = null;

    internal static void RecordMutatedCarriedFiles(IEnumerable<string> relativePaths)
    {
        if (Current.Value is not { } scope) return;
        foreach (var path in relativePaths)
            scope.MutatedCarriedFiles.Add(path.Replace('\\', '/'));
    }

    internal static bool IsMutatedCarriedFile(string relativePath) =>
        Current.Value?.MutatedCarriedFiles.Contains(relativePath.Replace('\\', '/')) == true;

    // Null when no assisted run is active, so the gate keeps its strict behaviour.
    public static Func<string, bool>? Accepts =>
        Current.Value is { } scope ? issue => scope.Accepted.Contains(issue) : null;

    public static AssistedProgramPlan? For(string program)
    {
        if (Current.Value is not { } scope) return null;
        var normalized = program.Replace('\\', '/');
        return scope.Plan.Programs.FirstOrDefault(p => p.Program == normalized)
            ?? scope.Plan.Programs.Where(p => Path.GetFileName(p.Program).Equals(Path.GetFileName(normalized), StringComparison.OrdinalIgnoreCase))
                .SingleOrDefaultIfMany();
    }

    private static T? SingleOrDefaultIfMany<T>(this IEnumerable<T> items) where T : class
    {
        var list = items.Take(2).ToList();
        return list.Count == 1 ? list[0] : null;
    }

    public static IReadOnlyList<PlatformBoundary> Boundaries() => Plan is { } plan ? PlatformBoundary.From(plan) : [];

    // The assumptions section for one program's prompt; empty for verified programs and outside assisted runs.
    public static string PromptBlock(string program, string targetLanguage)
    {
        if (For(program) is not { Label: AssistedLabels.Assumptions } plan) return "";
        var csharp = Helpers.ConversionNamespacePolicy.IsCSharp(targetLanguage);
        var boundary = Boundaries().FirstOrDefault(b => b.Program == plan.Program);
        var sb = new StringBuilder();
        if (boundary is not null)
        {
            sb.AppendLine(CultureInfo.InvariantCulture,
                $"Platform operations with unknown behaviour — call {boundary.InterfaceName} (shared namespace {Helpers.ConversionNamespacePolicy.ForSharedTypes(targetLanguage)}):");
            foreach (var method in boundary.Methods)
            {
                sb.AppendLine(CultureInfo.InvariantCulture, $"  • {(csharp ? PlatformBoundary.CSharpMethod(method) : PlatformBoundary.JavaMethod(method))}");
                sb.AppendLine(CultureInfo.InvariantCulture, $"      for: {method.Operation}{(method.Where is null ? "" : $" at {method.Where}")}");
            }
        }
        var callees = plan.Assumptions.Where(a => a.Kind is AssumptionKinds.CalleeNotConverted or AssumptionKinds.CalleeWithAssumptions).ToList();
        var calleeText = new StringBuilder();
        if (callees.Count > 0)
        {
            calleeText.AppendLine("Called programs:");
            foreach (var callee in callees)
                calleeText.AppendLine(CultureInfo.InvariantCulture, $"  • {callee.What} Call it through {callee.Boundary ?? "its call-target interface"}.");
        }
        var tables = plan.Assumptions.Where(a => a.Key.StartsWith("db2:", StringComparison.Ordinal)).ToList();
        var tableText = new StringBuilder();
        if (tables.Count > 0)
        {
            tableText.AppendLine("Db2 tables with no DDL (columns inferred from this program; mark them inferred):");
            foreach (var table in tables)
            {
                tableText.AppendLine(CultureInfo.InvariantCulture, $"  • {table.Operation}: {table.What}");
                foreach (var column in table.InferredColumns)
                    tableText.AppendLine(CultureInfo.InvariantCulture, $"      {column} (inferred)");
            }
        }
        var others = plan.Assumptions.Where(a => a.Kind == AssumptionKinds.UncheckedSql).ToList();
        var otherText = new StringBuilder();
        if (others.Count > 0)
        {
            otherText.AppendLine("SQL the parser did not check (convert as written):");
            foreach (var other in others)
                otherText.AppendLine(CultureInfo.InvariantCulture, $"  • {other.What}{(other.Where is null ? "" : $" ({other.Where})")}");
        }
        var repairs = plan.Assumptions.Where(a => a.Kind == AssumptionKinds.ParserRepair).ToList();
        if (repairs.Count > 0)
        {
            otherText.AppendLine("Source the parser repaired (convert it as repaired; no code change needed):");
            foreach (var repair in repairs)
                otherText.AppendLine(CultureInfo.InvariantCulture, $"  • {repair.What}{(repair.Where is null ? "" : $" ({repair.Where})")}");
        }
        return Environment.NewLine + Helpers.PromptLoader.LoadSectionValidated("RektContext", "AssistedAssumptions",
            new Dictionary<string, string>
            {
                ["Boundary"] = sb.ToString().TrimEnd(),
                ["Callees"] = calleeText.ToString().TrimEnd(),
                ["Tables"] = tableText.ToString().TrimEnd(),
                ["Other"] = otherText.ToString().TrimEnd(),
                ["Tag"] = "// " + PlatformBoundary.Tag,
            });
    }
}

public sealed record BoundaryMethod(string Name, string Operation, string? Where, string What);

// One generated interface per converted program with platform operations of unknown behaviour.
public sealed record PlatformBoundary(string Program, string InterfaceName, IReadOnlyList<BoundaryMethod> Methods)
{
    public const string Tag = "ASSUMPTION:";

    public static IReadOnlyList<PlatformBoundary> From(AssistedConversionPlan plan) => plan.Programs
        .Where(p => AssistedLabels.Converts(p.Label))
        .Select(p => new PlatformBoundary(p.Program, AssistedGapClassifier.BoundaryName(p.Program), p.Assumptions
            .Where(a => a.BoundaryMethod is not null)
            .GroupBy(a => a.BoundaryMethod!, StringComparer.Ordinal)
            .Select(g => new BoundaryMethod(g.Key, g.First().Operation ?? g.First().Key, g.First().Where, g.First().What))
            .OrderBy(m => m.Name, StringComparer.Ordinal).ToList()))
        .Where(b => b.Methods.Count > 0)
        .OrderBy(b => b.InterfaceName, StringComparer.Ordinal).ToList();

    public static string Comment(BoundaryMethod method) =>
        $"// {Tag} behaviour unknown: {OneLine(method.Operation)}{(method.Where is null ? "" : $" ({method.Where})")}";

    private static string OneLine(string text) => text.Replace('\n', ' ').Replace('\r', ' ');

    public static string JavaMethod(BoundaryMethod method) => $"int {method.Name}(Object... operands)";

    public static string CSharpMethod(BoundaryMethod method) =>
        $"int {char.ToUpperInvariant(method.Name[0])}{method.Name[1..]}(params object[] operands)";

    public string RenderJava(string sharedPackage)
    {
        var sb = new StringBuilder();
        sb.AppendLine(CultureInfo.InvariantCulture, $"// Generated for assisted conversion: platform operations of {Program} that have no contract yet.");
        sb.AppendLine("// Each method returns a CICS-style response code (0 = NORMAL). Implement it against the real platform.");
        sb.AppendLine(CultureInfo.InvariantCulture, $"package {sharedPackage};");
        sb.AppendLine();
        sb.AppendLine(CultureInfo.InvariantCulture, $"public interface {InterfaceName} {{");
        foreach (var method in Methods)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"    {Comment(method)}");
            sb.AppendLine(CultureInfo.InvariantCulture, $"    {JavaMethod(method)};");
        }
        sb.AppendLine("}");
        return sb.ToString();
    }

    public void RenderCSharp(StringBuilder sb)
    {
        sb.AppendLine(CultureInfo.InvariantCulture, $"    // Generated for assisted conversion: platform operations of {Program} that have no contract yet.");
        sb.AppendLine("    // Each method returns a CICS-style response code (0 = NORMAL). Implement it against the real platform.");
        sb.AppendLine(CultureInfo.InvariantCulture, $"    public interface {InterfaceName}");
        sb.AppendLine("    {");
        foreach (var method in Methods)
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"        {Comment(method)}");
            sb.AppendLine(CultureInfo.InvariantCulture, $"        {CSharpMethod(method)};");
        }
        sb.AppendLine("    }");
    }
}

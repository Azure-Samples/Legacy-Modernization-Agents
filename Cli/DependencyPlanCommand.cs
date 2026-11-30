using System.CommandLine;
using CobolToQuarkusMigration.Agents.Infrastructure.Facts;
using CobolToQuarkusMigration.Helpers;
using Microsoft.Extensions.Logging;

namespace CobolToQuarkusMigration.Cli;

public static class DependencyPlanCommand
{
    public static Command Build(ILoggerFactory loggerFactory)
    {
        var command = new Command("dependency-plan", "Plan which programs may convert, from existing disk evidence, without model calls, parsing or graph writes.");
        var source = new Option<string>("--source") { IsRequired = true };
        var facts = new Option<string>("--facts") { IsRequired = true };
        var output = new Option<string>("--output") { IsRequired = true };
        var mode = new Option<string>("--mode", () => "assisted",
            "assisted (default): Verified / Converted with assumptions / Blocked / Skipped per program. draft: eligible whole programs only.");
        var record = new Option<string?>("--record",
            "Earlier conversion output folder (or its assisted-conversion-record.json); lists programs that need re-conversion.");
        command.AddOption(source);
        command.AddOption(facts);
        command.AddOption(output);
        command.AddOption(mode);
        command.AddOption(record);
        command.SetHandler(async (string sourceRoot, string factsRoot, string outputRoot, string planMode, string? recordPath) =>
        {
            if (planMode is not ("assisted" or "draft"))
                throw new ArgumentException("--mode must be 'assisted' or 'draft'; the assisted plan also says whether strict would pass.");
            sourceRoot = Path.GetFullPath(sourceRoot);
            factsRoot = Path.GetFullPath(factsRoot);
            outputRoot = Path.GetFullPath(outputRoot);
            if (!Directory.Exists(sourceRoot) || !Directory.Exists(factsRoot))
                throw new ArgumentException("Supply existing source and facts directories; missing inputs cannot authorize conversion.");
            if (Directory.Exists(outputRoot) && Directory.EnumerateFileSystemEntries(outputRoot).Any())
                throw new ArgumentException("Planning output must be a fresh empty directory, separate from source/evidence.");
            var helper = new FileHelper(loggerFactory.CreateLogger<FileHelper>());
            var files = (await helper.ScanDirectoryForCobolFilesAsync(sourceRoot))
                .Where(file => SourceTypeRegistry.IsCobolProgram(file.FileName)).ToList();
            if (planMode == "assisted")
            {
                var previous = recordPath is null ? null : AssistedConversionRecord.Load(Path.GetFullPath(recordPath))
                    ?? throw new ArgumentException($"No {AssistedConversionRecord.FileName} found at {recordPath}.");
                var settings = new Models.ConversionSettings();
                var assisted = AssistedConversionPlanner.Assess(new(factsRoot), factsRoot, files, sourceRoot,
                    new AssistedThresholds(settings.AssumptionLimit, settings.AssumptionShare), previous);
                assisted.Save(outputRoot);
                foreach (var line in AssistedConversionReport.TerminalSummary(assisted))
                    Console.WriteLine(line);
                Console.WriteLine(assisted.Verified
                    ? "Strict mode would also pass: every program is Verified."
                    : "Strict mode would refuse this run: not every program is Verified.");
                Console.WriteLine("No model calls.");
                return;
            }
            var plan = DraftConversionPlanner.Assess(new(factsRoot), factsRoot, files, sourceRoot);
            plan.Save(outputRoot);
            Console.WriteLine($"Draft plan: {plan.Status}; {plan.Programs.Count(p => p.Status == "eligible")} eligible whole programs. NOT VERIFIED. No model calls.");
        }, source, facts, output, mode, record);
        return command;
    }
}

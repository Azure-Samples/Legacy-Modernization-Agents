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
        var output = new Option<string?>("--output", "Fresh empty folder for the plan files; omit to print the plan only (dry run).");
        var mode = new Option<string>("--mode", () => "assisted",
            "assisted (default): Verified / Converted with assumptions / Blocked / Skipped per program. draft: eligible whole programs only.");
        var record = new Option<string?>("--record",
            "Earlier conversion output: a run folder, a language folder such as output/java (all its runs), or an "
            + "assisted-conversion-record.json. Lists programs that are unchanged and programs that need re-conversion.");
        var target = new Option<string?>("--target", "Java/Quarkus, Java/Spring or C#: only earlier records for this target count.");
        var programs = new Option<string?>("--programs", "Comma-separated programs to plan, by name or source-relative path; empty plans all.");
        var reconvertAll = new Option<bool>("--reconvert-all", () => false, "Plan as if every program converts again.");
        command.AddOption(source);
        command.AddOption(facts);
        command.AddOption(output);
        command.AddOption(mode);
        command.AddOption(record);
        command.AddOption(target);
        command.AddOption(programs);
        command.AddOption(reconvertAll);
        command.SetHandler(async context =>
        {
            var sourceRoot = context.ParseResult.GetValueForOption(source)!;
            var factsRoot = context.ParseResult.GetValueForOption(facts)!;
            var outputRoot = context.ParseResult.GetValueForOption(output);
            var planMode = context.ParseResult.GetValueForOption(mode)!;
            var recordPath = context.ParseResult.GetValueForOption(record);
            var targetName = context.ParseResult.GetValueForOption(target);
            if (planMode is not ("assisted" or "draft"))
                throw new ArgumentException("--mode must be 'assisted' or 'draft'; the assisted plan also says whether strict would pass.");
            sourceRoot = Path.GetFullPath(sourceRoot);
            factsRoot = Path.GetFullPath(factsRoot);
            outputRoot = outputRoot is null ? null : Path.GetFullPath(outputRoot);
            if (!Directory.Exists(sourceRoot) || !Directory.Exists(factsRoot))
                throw new ArgumentException("Supply existing source and facts directories; missing inputs cannot authorize conversion.");
            if (outputRoot is not null && Directory.Exists(outputRoot) && Directory.EnumerateFileSystemEntries(outputRoot).Any())
                throw new ArgumentException("Planning output must be a fresh empty directory, separate from source/evidence.");
            if (outputRoot is null && planMode != "assisted")
                throw new ArgumentException("--output is required for the draft plan.");
            var helper = new FileHelper(loggerFactory.CreateLogger<FileHelper>());
            if (context.ParseResult.GetValueForOption(programs) is { Length: > 0 } selection)
                helper.ProgramSelection = selection.Split(',', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries).ToList();
            var files = (await helper.ScanDirectoryForCobolFilesAsync(sourceRoot))
                .Where(file => SourceTypeRegistry.IsCobolProgram(file.FileName)).ToList();
            if (planMode == "assisted")
            {
                // A missing history is normal for a first run; a named record file that is missing is not.
                var previous = recordPath is null ? null
                    : File.Exists(recordPath) ? AssistedConversionRecord.Load(Path.GetFullPath(recordPath))
                    : Directory.Exists(recordPath) ? AssistedConversionRecord.History(recordPath, sourceRoot, targetName)
                    : throw new ArgumentException($"No {AssistedConversionRecord.FileName} found at {recordPath}.");
                var settings = new Models.ConversionSettings();
                var assisted = AssistedConversionPlanner.Assess(new(factsRoot), factsRoot, files, sourceRoot,
                    new AssistedThresholds(settings.AssumptionLimit, settings.AssumptionShare), previous)
                    with { SourceRoot = sourceRoot, Target = targetName };
                // Planning never copies output; the conversion run does that.
                assisted = AssistedIncremental.SkipUnchanged(assisted, previous, outputRoot ?? sourceRoot,
                    context.ParseResult.GetValueForOption(reconvertAll) || settings.ReconvertAll, copy: false);
                if (outputRoot is not null) assisted.Save(outputRoot);
                foreach (var line in AssistedConversionReport.TerminalSummary(assisted))
                    Console.WriteLine(line);
                Console.WriteLine(assisted.Verified
                    ? "Strict mode would also pass: every program is Verified."
                    : "Strict mode would refuse this run: not every program is Verified.");
                Console.WriteLine("No model calls.");
                return;
            }
            var plan = DraftConversionPlanner.Assess(new(factsRoot), factsRoot, files, sourceRoot);
            plan.Save(outputRoot!);
            Console.WriteLine($"Draft plan: {plan.Status}; {plan.Programs.Count(p => p.Status == "eligible")} eligible whole programs. NOT VERIFIED. No model calls.");
        });
        return command;
    }
}

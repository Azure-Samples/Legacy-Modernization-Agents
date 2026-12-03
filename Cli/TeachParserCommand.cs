using System.CommandLine;
using Starforge.Cobol.Dialect;

namespace CobolToQuarkusMigration.Cli;

// teach-parser report|run|list|remove|promote|share|forget. Only "run" talks to the AI endpoint: automatically once the
// person has agreed for the estate folders and endpoint, or group by group with --review. "promote" moves a verified
// generic rule into git-tracked contracts/starforge-dialect.json; "share" writes a note and sends nothing unless --github.
public static class TeachParserCommand
{
    public const string DefaultRulesPath = "Config/starforge-dialect.local.json";
    public const string DefaultSharedRulesPath = "contracts/starforge-dialect.json";

    public static Command Build(Func<TeachAiEndpoint> endpoint)
    {
        var cmd = new Command("teach-parser", "Teach Starforge your site's own COBOL words, using your AI endpoint (local rules stay in " + DefaultRulesPath + "; shared generic rules live in " + DefaultSharedRulesPath + ").");

        var rulesOption = new Option<string>("--rules", () => DefaultRulesPath, "Local site rules file (git-ignored).");
        var sharedRulesOption = new Option<string>("--shared-rules", () => DefaultSharedRulesPath, "Shared generic rules file tracked in git ('none' disables).");
        Option<string[]> SourceOption() => Existing(new("--source", "Estate folder (repeatable).") { IsRequired = true, AllowMultipleArgumentsPerToken = false });

        var reportSource = SourceOption();
        var report = new Command("report", "List what Starforge cannot read, grouped. Sends nothing.");
        report.AddOption(reportSource);
        report.AddOption(rulesOption);
        report.AddOption(sharedRulesOption);
        report.SetHandler((string[] sources, string rulesPath, string sharedRulesPath) =>
            Environment.ExitCode = Guard(rulesPath, sharedRulesPath, (_, _, merged) =>
                new TeachParser(Console.In, Console.Out).Report(TeachScan.Run(sources, merged), rulesPath)),
            reportSource, rulesOption, sharedRulesOption);

        var runSource = SourceOption();
        var reviewOption = new Option<bool>("--review", "Decide group by group what is sent and saved, instead of teaching automatically.");
        var agreeOption = new Option<bool>("--agree", "Agree to send excerpts from these estate folders to your AI endpoint automatically (remembered).");
        var run = new Command("run", "Ask your AI endpoint about each group, check each proposed rule against the whole estate and save the ones that pass. Asks once per estate before sending; --review asks per group.");
        run.AddOption(runSource);
        run.AddOption(rulesOption);
        run.AddOption(sharedRulesOption);
        run.AddOption(reviewOption);
        run.AddOption(agreeOption);
        run.SetHandler(async (string[] sources, string rulesPath, string sharedRulesPath, bool review, bool agree) =>
        {
            if (review && Console.IsInputRedirected)
            {
                Console.Error.WriteLine("teach-parser run --review asks before sending anything, so it needs a terminal. Use 'teach-parser report' in scripts.");
                Environment.ExitCode = 2;
                return;
            }

            if (!TryLoad(rulesPath, sharedRulesPath, out var localRules, out var sharedRules, out _))
            {
                return;
            }

            var options = new TeachRunOptions(
                Automatic: !review,
                Consent: new TeachConsent(TeachConsent.DefaultPath, TeachConsent.DefaultSourceFolder),
                Agree: agree,
                CanAsk: !Console.IsInputRedirected,
                JournalRoot: TeachJournal.Folder,
                Notes: new TeachNotes(TeachNotes.DefaultFolder),
                UsageLog: Helpers.AiUsageLog.ForRepository(),
                Answers: new TeachAnswers(TeachAnswers.DefaultPath),
                SharedRules: sharedRules);
            Environment.ExitCode = await new TeachParser(Console.In, Console.Out).RunAsync(sources, rulesPath, localRules, endpoint, options);
        }, runSource, rulesOption, sharedRulesOption, reviewOption, agreeOption);

        var list = new Command("list", "Show the local taught rules and shared generic rules.");
        list.AddOption(rulesOption);
        list.AddOption(sharedRulesOption);
        list.SetHandler((string rulesPath, string sharedRulesPath) =>
            Environment.ExitCode = Guard(rulesPath, sharedRulesPath, (local, shared, _) =>
                new TeachParser(Console.In, Console.Out).List(local, rulesPath, new TeachNotes(TeachNotes.DefaultFolder), shared, EffectiveSharedPath(sharedRulesPath))),
            rulesOption, sharedRulesOption);

        var idArgument = new Argument<string>("id", "Rule id (see teach-parser list).");
        var remove = new Command("remove", "Remove a local taught rule.");
        remove.AddArgument(idArgument);
        remove.AddOption(rulesOption);
        remove.SetHandler((string id, string rulesPath) =>
            Environment.ExitCode = Guard(rulesPath, rules => new TeachParser(Console.In, Console.Out).Remove(rules, rulesPath, id)), idArgument, rulesOption);

        var promoteId = new Argument<string>("id", "Local generic rule id to promote into shared git-tracked rules.");
        var promoteSource = Existing(new Option<string[]>("--source", "Estate folder whose names the rule is checked against (repeatable).") { AllowMultipleArgumentsPerToken = false });
        var promote = new Command("promote", "Promote a generic taught rule from local rules into git-tracked contracts/starforge-dialect.json after checking estate names.");
        promote.AddArgument(promoteId);
        promote.AddOption(rulesOption);
        promote.AddOption(sharedRulesOption);
        promote.AddOption(promoteSource);
        promote.SetHandler((string id, string rulesPath, string sharedRulesPath, string[] sources) =>
        {
            var targetShared = EffectiveSharedPath(sharedRulesPath);
            if (targetShared is null)
            {
                Console.Error.WriteLine("error: --shared-rules cannot be 'none' when promoting a rule.");
                Environment.ExitCode = 2;
                return;
            }

            Environment.ExitCode = Guard(rulesPath, sharedRulesPath, (local, shared, _) =>
                new TeachParser(Console.In, Console.Out).Promote(local, rulesPath, shared, targetShared, id, EstateNames.From(sources ?? [])));
        }, promoteId, rulesOption, sharedRulesOption, promoteSource);

        var shareId = new Argument<string>("id", "Rule or note id (see teach-parser list).");
        var shareSource = Existing(new Option<string[]>("--source", "Estate folder whose names the note is checked against (repeatable).") { AllowMultipleArgumentsPerToken = false });
        var githubOption = new Option<bool>("--github", "After you read the note and confirm, post it as a public issue with gh.");
        var share = new Command("share", "Write a note for the Starforge team (a generic rule with a made-up example, or a masked parser-gap note), checked against your estate's names. Sends nothing unless --github and you confirm.");
        share.AddArgument(shareId);
        share.AddOption(rulesOption);
        share.AddOption(sharedRulesOption);
        share.AddOption(shareSource);
        share.AddOption(githubOption);
        share.SetHandler((string id, string rulesPath, string sharedRulesPath, string[] sources, bool github) =>
            Environment.ExitCode = Guard(rulesPath, sharedRulesPath, (_, _, merged) => new TeachParser(Console.In, Console.Out).Share(merged, id,
                new TeachNotes(TeachNotes.DefaultFolder), EstateNames.From(sources ?? []), github, canAsk: !Console.IsInputRedirected)),
            shareId, rulesOption, sharedRulesOption, shareSource, githubOption);

        var forget = new Command("forget", "Withdraw your agreement to send excerpts automatically; the next run asks again.");
        forget.SetHandler(() =>
        {
            var consent = new TeachConsent(TeachConsent.DefaultPath);
            Console.WriteLine(consent.Forget()
                ? $"Removed {consent.FilePath}. The next teach-parser run asks before sending anything."
                : "There was no agreement to withdraw.");
        });

        cmd.AddCommand(report);
        cmd.AddCommand(run);
        cmd.AddCommand(list);
        cmd.AddCommand(remove);
        cmd.AddCommand(promote);
        cmd.AddCommand(share);
        cmd.AddCommand(forget);
        return cmd;
    }

    private static string? EffectiveSharedPath(string? sharedRulesPath)
        => string.IsNullOrWhiteSpace(sharedRulesPath) || sharedRulesPath.Equals("none", StringComparison.OrdinalIgnoreCase)
            ? null
            : sharedRulesPath;

    // A mistyped folder would otherwise be read as an empty estate, and share would check the note against no names.
    private static Option<string[]> Existing(Option<string[]> option)
    {
        option.AddValidator(result =>
        {
            var missing = result.GetValueOrDefault<string[]>()?.FirstOrDefault(folder => !Directory.Exists(folder));
            if (missing is not null)
            {
                result.ErrorMessage = $"No folder '{missing}'.";
            }
        });
        return option;
    }

    public static DialectRules LoadRules(string rulesPath)
        => File.Exists(rulesPath) ? DialectRules.Load(Path.GetFullPath(rulesPath)) : DialectRules.Empty;

    public static DialectRules LoadSharedRules(string? sharedRulesPath)
        => EffectiveSharedPath(sharedRulesPath) is { } path && File.Exists(path)
            ? DialectRules.Load(Path.GetFullPath(path))
            : DialectRules.Empty;

    public static DialectRules LoadRules(string rulesPath, string? sharedRulesPath)
        => DialectRules.Merge(LoadSharedRules(sharedRulesPath), LoadRules(rulesPath));

    private static int Guard(string rulesPath, Func<DialectRules, int> action)
        => TryLoad(rulesPath, null, out var local, out _, out _) ? action(local) : 2;

    private static int Guard(string rulesPath, string? sharedRulesPath, Func<DialectRules, DialectRules, DialectRules, int> action)
        => TryLoad(rulesPath, sharedRulesPath, out var local, out var shared, out var merged) ? action(local, shared, merged) : 2;

    private static bool TryLoad(string rulesPath, string? sharedRulesPath, out DialectRules localRules, out DialectRules sharedRules, out DialectRules mergedRules)
    {
        var failingPath = rulesPath;
        try
        {
            if (EffectiveSharedPath(sharedRulesPath) is { } sp)
            {
                failingPath = sp;
                sharedRules = LoadSharedRules(sp);
            }
            else
            {
                sharedRules = DialectRules.Empty;
            }

            failingPath = rulesPath;
            localRules = LoadRules(rulesPath);
            mergedRules = DialectRules.Merge(sharedRules, localRules);
            return true;
        }
        catch (Exception ex) when (ex is InvalidDataException or IOException)
        {
            Console.Error.WriteLine($"error: {ex.Message}");
            Console.Error.WriteLine($"Fix or remove {failingPath}; './doctor.sh teach-parser list' shows what it holds.");
            localRules = DialectRules.Empty;
            sharedRules = DialectRules.Empty;
            mergedRules = DialectRules.Empty;
            Environment.ExitCode = 2;
            return false;
        }
    }
}

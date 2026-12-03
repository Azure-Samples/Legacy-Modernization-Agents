using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Agents;
using Microsoft.Extensions.AI;
using Microsoft.Extensions.Logging.Abstractions;
using Starforge.Cobol.Dialect;

namespace CobolToQuarkusMigration.Cli;

// The customer's own AI endpoint, described before anything is sent and created only after consent.
public sealed record TeachAiEndpoint(string Service, string Endpoint, string Model, Func<IChatClient> CreateClient);

public sealed record TeachAnswer(string Category, string Explanation, string? RuleKind, string? End, string? Word = null);

// Automatic runs send each group without asking, once the person has agreed for these estate folders and this endpoint
// (Consent), and save a rule only when its check passes. CanAsk is false without a terminal.
public sealed record TeachRunOptions(
    bool Automatic = false,
    TeachConsent? Consent = null,
    bool Agree = false,
    bool CanAsk = true,
    string? JournalRoot = null,
    TeachNotes? Notes = null,
    string? SensitiveTermsPath = EstateNames.SensitiveTermsPath,
    Helpers.AiUsageLog? UsageLog = null,
    TeachAnswers? Answers = null,
    DialectRules? SharedRules = null);

// Teaches Starforge the site's own COBOL words. The AI only classifies a pseudonymised excerpt; the rule itself is
// built from what Starforge found, checked by reading the whole estate again, and saved only when the person agrees.
public sealed partial class TeachParser(TextReader input, TextWriter output)
{
    // The journal folder name is the id the AI Loop shows for this teach run.
    private static string? TeachSession(TeachJournal? journal) =>
        journal is null ? null : Path.GetFileName(Path.GetDirectoryName(Path.GetFullPath(journal.FilePath)));

    public const string IssuesUrl = "https://github.com/Azure-Samples/Legacy-Modernization-Agents/issues/new";

    private static readonly string[] Categories = ["dialect-rule", "source-error", "not-cobol", "missing-copybook", "parser-gap"];

    private static readonly Dictionary<string, string> CodeMeaning = new(StringComparer.Ordinal)
    {
        ["expected-division-header"] = "the file does not start like a COBOL program",
        ["parser-gap"] = "Starforge read past text it did not understand",
        ["unexpected-data-text"] = "text in the DATA DIVISION that is not a data description",
        ["invalid-statement"] = "a statement Starforge could not read",
        ["unterminated-literal"] = "a quoted literal without its closing quote",
        ["unexpected-character"] = "a character COBOL does not allow here",
        ["exec-without-end-exec"] = "an EXEC block without END-EXEC",
        ["malformed-copy-statement"] = "a COPY statement Starforge could not read",
        ["taught-statement-boundary"] = "a taught statement whose end Starforge could not find",
        ["unsupported-statement"] = "a legacy or vendor statement Starforge does not parse yet",
        ["exec-unknown-kind"] = "an EXEC interface Starforge does not know",
        ["expected-statement"] = "Starforge expected a statement here",
        ["missing-period"] = "a period Starforge expected is missing",
    };

    public static string Meaning(string code) => CodeMeaning.GetValueOrDefault(code, code.Replace('-', ' '));

    public int Report(TeachScan scan, string rulesPath)
    {
        WriteSummary(scan, rulesPath);
        if (scan.Groups.Count > 0)
        {
            output.WriteLine();
            output.WriteLine("Teach Starforge these with your own AI endpoint: ./doctor.sh teach-parser");
        }

        return 0;
    }

    public async Task<int> RunAsync(IReadOnlyList<string> roots, string rulesPath, DialectRules rules, Func<TeachAiEndpoint> endpoint,
        TeachRunOptions? options = null, CancellationToken cancellationToken = default)
    {
        options ??= new TeachRunOptions();
        var sharedRules = options.SharedRules ?? DialectRules.Empty;
        var localRules = rules;
        var scan = TeachScan.Run(roots, DialectRules.Merge(sharedRules, localRules));
        WriteSummary(scan, rulesPath);
        if (scan.Groups.Count == 0)
        {
            return 0;
        }

        TeachAiEndpoint ai;
        try
        {
            ai = endpoint();
        }
        catch (Exception ex) when (ex is InvalidOperationException or ArgumentException or IOException)
        {
            output.WriteLine($"Your AI endpoint is not set up ({ex.Message}). Run ./doctor.sh setup first.");
            return 1;
        }

        var automatic = options.Automatic;
        if (automatic && options.Consent?.Covers(roots, ai) != true)
        {
            switch (AskConsent(scan, ai, options))
            {
                case "y":
                    options.Consent?.Give(roots, ai);
                    break;
                case "r":
                    automatic = false;
                    break;
                case "none":
                    return 2;
                default:
                    output.WriteLine("Nothing sent.");
                    return 0;
            }
        }

        var journal = options.JournalRoot is null ? null : TeachJournal.Start(options.JournalRoot, roots, rulesPath, scan, automatic, output);
        journal?.Endpoint(ai);
        if (automatic)
        {
            output.WriteLine();
            output.WriteLine($"Teaching automatically with {ai.Service} ({ai.Endpoint}, model {ai.Model}).");
            output.WriteLine("A rule is saved only when it fixes every place in its group and changes nothing else.");
            if (journal is not null)
            {
                output.WriteLine($"The exact text sent for each group is kept in {journal.FilePath} and shown in the portal's AI Loop tab.");
            }
        }

        EstateNames? estateNames = null;
        IChatClient? client = null;
        ParserTeachAgent? agent = null;
        var visited = new HashSet<string>(StringComparer.Ordinal);
        var saved = new List<string>();
        var status = "completed";
        string? stopReason = null;
        var failedCallsInARow = 0;
        try
        {
            while (scan.Groups.FirstOrDefault(g => !visited.Contains(g.Key)) is { } group)
            {
                visited.Add(group.Key);
                var site = group.Sites[0];
                var names = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
                var excerpt = scan.Excerpt(site, names);
                var missing = scan.Programs.Where(p => group.Programs.Contains(p.Program) && p.MissingCopybooks.Count > 0).ToList();
                var prompt = UserPrompt(group, excerpt, missing.Count > 0);

                output.WriteLine();
                output.WriteLine($"── {Label(group)}: {Meaning(group.Code)}");
                output.WriteLine($"   {group.Places} place(s) in {group.Programs.Count} program(s). First one: {site.File} line {site.Line}");
                if (missing.Count > 0)
                {
                    output.WriteLine($"   {missing.Count} of these program(s) miss copybooks; the problem may come from those.");
                }

                journal?.Group(group, Label(group), Meaning(group.Code), missing.Count, prompt);
                var answerKey = options.Answers is null ? null : TeachAnswers.Key(ai, SystemPrompt, prompt);
                var earlier = answerKey is null ? null : options.Answers!.Find(answerKey);
                string send;
                if (earlier is { } previous)
                {
                    output.WriteLine($"   Your AI answered this exact text before ({previous.At}); reusing that answer. Nothing sent.");
                    send = "reuse";
                }
                else if (automatic)
                {
                    output.WriteLine($"   Sending it to {ai.Service}…");
                    send = "y";
                }
                else
                {
                    output.WriteLine();
                    output.WriteLine($"   This is exactly what would be sent to {ai.Service} ({ai.Endpoint}, model {ai.Model}).");
                    output.WriteLine("   Names from your code are replaced by W1, W2, …; comments and literal contents are removed.");
                    output.WriteLine("   It is still your code's structure; your endpoint's own data terms apply.");
                    output.WriteLine();
                    output.WriteLine(Indent(prompt));
                    output.WriteLine();
                    send = Ask("   Send it? [y]es / [s]kip / [q]uit (default skip): ");
                }

                if (send == "q")
                {
                    journal?.Decision("quit");
                    status = "stopped";
                    break;
                }

                if (send is not ("y" or "reuse"))
                {
                    journal?.Decision("skipped");
                    continue;
                }

                journal?.Decision(send == "y" ? "sent" : "reused");

                TeachAnswer answer;
                try
                {
                    string reply;
                    if (earlier is not null)
                    {
                        reply = earlier.Value.Reply;
                    }
                    else
                    {
                        client ??= options.UsageLog is { } usageLog
                            ? usageLog.Wrap(Helpers.AiUsageLog.Teach, TeachSession(journal), "ParserTeachAgent", ai.Model, ai.CreateClient(),
                                Helpers.AiUsageLog.ServiceName(ai.Service), Helpers.AiUsageLog.TeachEndpoint)
                            : ai.CreateClient();
                        agent ??= new ParserTeachAgent(client, NullLogger<ParserTeachAgent>.Instance, ai.Model);
                        reply = await agent.AskAsync(SystemPrompt, prompt, cancellationToken);
                        failedCallsInARow = 0;
                    }

                    try
                    {
                        answer = ParseAnswer(reply);
                    }
                    catch (InvalidDataException)
                    {
                        journal?.Answer(new TeachAnswer("(unreadable)", string.Empty, null, null), reply);
                        options.Answers?.Forget(answerKey!);
                        throw;
                    }

                    journal?.Answer(answer, reply);
                    if (earlier is null)
                    {
                        options.Answers?.Keep(answerKey!, reply);
                    }
                }
                catch (Exception ex) when (ex is InvalidDataException or HttpRequestException or InvalidOperationException or TaskCanceledException)
                {
                    output.WriteLine($"   The AI answer could not be used ({ex.Message}). Nothing saved.");
                    journal?.AnswerFailed(ex.Message);
                    journal?.Outcome("The AI answer could not be used. Nothing saved.");
                    // Retries already ran inside the call; a second group failing the same way means the endpoint is down.
                    if (ex is not InvalidDataException && ++failedCallsInARow >= 2)
                    {
                        stopReason = "Two calls in a row failed after their retries, so nothing more was sent. Check the endpoint with ./doctor.sh setup and run again.";
                        output.WriteLine($"   {stopReason}");
                        status = "stopped";
                        break;
                    }

                    continue;
                }

                output.WriteLine($"   Your AI says: {answer.Category}. {answer.Explanation}");
                if (Candidate(group, answer, scan.Rules, names) is not { } rule)
                {
                    var advice = NoRuleAdvice(answer, missing);
                    output.WriteLine(advice);
                    if (answer.Category == "parser-gap" && earlier is not null)
                    {
                        const string written = "   The note for this answer was left when it was first given; ./doctor.sh teach-parser list shows the notes.";
                        output.WriteLine(written);
                        advice += "\n" + written;
                    }
                    else if (answer.Category == "parser-gap" && options.Notes is { } notes)
                    {
                        estateNames ??= EstateNames.From(roots, options.SensitiveTermsPath);
                        advice += "\n" + WriteGapNote(notes, estateNames, group, answer, excerpt, journal);
                    }

                    journal?.Outcome(advice);
                    continue;
                }

                DialectRules localCandidate;
                DialectRules candidate;
                try
                {
                    localCandidate = localRules.With(rule);
                    candidate = DialectRules.Merge(sharedRules, localCandidate);
                }
                catch (InvalidDataException ex)
                {
                    output.WriteLine($"   That rule is not allowed ({ex.Message}). Nothing saved.");
                    journal?.Outcome($"That rule is not allowed ({ex.Message}). Nothing saved.");
                    continue;
                }

                output.WriteLine($"   Proposed rule: {Describe(rule)}");
                journal?.Rule(rule, Describe(rule));
                output.WriteLine("   Checking it by reading the whole estate again…");
                var check = scan.Verify(group, candidate);
                WriteVerification(check, group);
                journal?.Verified(check, group.Places);
                if (!check.Passed)
                {
                    output.WriteLine("   Not saved: a rule must fix every place in this group and change nothing else.");
                    journal?.Outcome("Not saved: a rule must fix every place in this group and change nothing else.");
                    continue;
                }

                if (rule.Kind == DialectRuleKind.Statement && rule.End == DialectRule.CommentEnd)
                {
                    output.WriteLine("   Comment-only statement: recorded with effects none.");
                    journal?.Effects("Comment-only statement: recorded with effects none.");
                }
                else if (rule.Kind is DialectRuleKind.Statement or DialectRuleKind.Exec && automatic)
                {
                    output.WriteLine("   Kept as effects unknown: programs that use it stay Partial in the evidence.");
                    journal?.Effects("Effects unknown (automatic run): programs that use it stay Partial in the evidence.");
                }
                else if (rule.Kind is DialectRuleKind.Statement or DialectRuleKind.Exec)
                {
                    var label = rule.Kind == DialectRuleKind.Exec ? $"EXEC {rule.Word}" : rule.Word!;
                    var effects = Ask($"   Can {label} change data or decide what runs next? Answer n only if you are sure it does neither. [n]o / [u]nsure (default unsure): ");
                    if (effects == "n")
                    {
                        rule = rule with { Effects = StatementEffects.None };
                        localCandidate = localRules.With(rule);
                        candidate = DialectRules.Merge(sharedRules, localCandidate);
                        journal?.Effects("You said it changes no data and does not decide what runs next.");
                    }
                    else
                    {
                        output.WriteLine("   Kept as effects unknown: programs that use it stay Partial in the evidence.");
                        journal?.Effects("Effects unknown: programs that use it stay Partial in the evidence.");
                    }
                }

                if (!automatic && Ask($"   Save rule '{rule.Id}' to {rulesPath}? [y/N]: ") != "y")
                {
                    journal?.Outcome("You chose not to save it.");
                    continue;
                }

                Save(rulesPath, localCandidate);
                localRules = localCandidate;
                saved.Add(rule.Id);
                // After 'remove', the rule should be asked about again rather than restored from an old answer.
                if (answerKey is not null)
                {
                    options.Answers!.Forget(answerKey);
                }

                journal?.Outcome(automatic ? $"Saved automatically to {rulesPath}; remove it with teach-parser remove {rule.Id}." : $"Saved to {rulesPath}.", saved: true);
                output.WriteLine($"   Saved. Reading the estate again with {candidate.Rules.Count} rule(s)…");
                scan = TeachScan.Run(roots, candidate);
            }
        }
        catch (Exception ex)
        {
            journal?.Finish("failed", null, ex.Message);
            journal = null;
            throw;
        }
        finally
        {
            client?.Dispose();
        }

        journal?.Finish(status, scan, stopReason);

        output.WriteLine();
        output.WriteLine(saved.Count == 0
            ? "No rules saved."
            : $"Saved {saved.Count} rule(s): {string.Join(", ", saved)}. Remove one with ./doctor.sh teach-parser remove <id>.");
        if (saved.Count > 0 || estateNames is not null)
        {
            output.WriteLine("To share a rule or note with the Starforge team (your choice; nothing is sent): ./doctor.sh teach-parser share <id>");
        }

        WriteSummary(scan, rulesPath);
        return 0;
    }

    public int List(DialectRules rules, string rulesPath, TeachNotes? notes = null, DialectRules? sharedRules = null, string? sharedRulesPath = null)
    {
        if (rules.IsEmpty)
        {
            output.WriteLine($"No taught rules ({rulesPath}).");
        }
        else
        {
            output.WriteLine($"{rules.Rules.Count} taught rule(s) in {rulesPath} (sha256 {rules.Sha256[..12]}):");
            foreach (var r in rules.Rules)
            {
                output.WriteLine($"  {r.Id,-24} {Describe(r)}{(string.IsNullOrWhiteSpace(r.Reason) ? string.Empty : " — " + r.Reason)}");
            }
        }

        if (sharedRules is { IsEmpty: false } && !string.IsNullOrWhiteSpace(sharedRulesPath))
        {
            output.WriteLine($"{sharedRules.Rules.Count} shared generic rule(s) in {sharedRulesPath} (sha256 {sharedRules.Sha256[..12]}):");
            foreach (var r in sharedRules.Rules)
            {
                output.WriteLine($"  {r.Id,-24} {Describe(r)}{(string.IsNullOrWhiteSpace(r.Reason) ? string.Empty : " — " + r.Reason)}");
            }
        }

        if (notes?.Ids() is { Count: > 0 } ids)
        {
            output.WriteLine($"Notes for the Starforge team in {notes.FolderPath} (nothing sent; share one with teach-parser share <id>):");
            foreach (var id in ids)
            {
                output.WriteLine($"  {id,-24} {TeachNotes.Title(File.ReadAllText(notes.PathOf(id)))}");
            }
        }

        return 0;
    }

    public int Remove(DialectRules rules, string rulesPath, string id)
    {
        if (rules.Rules.All(r => r.Id != id))
        {
            output.WriteLine($"No rule '{id}' in {rulesPath}.");
            return 1;
        }

        Save(rulesPath, rules.Without(id));
        output.WriteLine($"Removed rule '{id}'. The next scan reads without it.");
        return 0;
    }

    // Promotes a verified generic rule from git-ignored local rules into git-tracked shared rules after checking estate names.
    public int Promote(DialectRules localRules, string localRulesPath, DialectRules sharedRules, string sharedRulesPath, string id, EstateNames names)
    {
        if (localRules.Rules.FirstOrDefault(r => r.Id == id) is not { } rule)
        {
            if (sharedRules.Rules.Any(r => r.Id == id))
            {
                output.WriteLine($"Rule '{id}' is already in {sharedRulesPath}.");
                return 0;
            }

            output.WriteLine($"No rule '{id}' in {localRulesPath}.");
            return 1;
        }

        if (rule.Kind == DialectRuleKind.NotProgram)
        {
            output.WriteLine($"Rule '{id}' lists estate-specific file paths, so it cannot be promoted to shared git-tracked rules.");
            return 1;
        }

        var word = rule.Word!;
        if (names.Contains(word) || names.Hits(id).Count > 0)
        {
            output.WriteLine($"Not promoted: '{word}' matches a name in your estate or {EstateNames.SensitiveTermsPath}. Keep site-specific words in {localRulesPath}.");
            return 1;
        }

        var clean = rule with { Paths = null, Reason = null };
        var updatedShared = DialectRules.Merge(sharedRules, DialectRules.Create([clean], sharedRulesPath), sharedRulesPath);
        Save(sharedRulesPath, updatedShared);
        Save(localRulesPath, localRules.Without(id));
        output.WriteLine($"Promoted rule '{id}' to {sharedRulesPath} and removed it from {localRulesPath}.");
        return 0;
    }

    // Writes a note for the Starforge team and sends nothing. It holds a generic rule and a made-up example, or a parser-gap
    // note written during a run; either way it is checked against the estate's names first. Posting it to GitHub is the
    // person's choice: only with --github, after they read it and confirm.
    public int Share(DialectRules rules, string id, TeachNotes notes, EstateNames names, bool github = false, bool canAsk = true,
        Func<string, string, (int Exit, string Output)?>? post = null)
    {
        string note;
        if (rules.Rules.FirstOrDefault(r => r.Id == id) is { } rule)
        {
            if (rule.Kind == DialectRuleKind.NotProgram)
            {
                output.WriteLine($"Rule '{id}' only lists files from your estate, so it is never shared: nothing in it is generic,");
                output.WriteLine("and the file names themselves belong to your estate.");
                return 1;
            }

            var word = rule.Word!;
            if (names.Contains(word))
            {
                var neutral = Neutral(word);
                output.WriteLine($"{word} is also a name in your estate (or in {EstateNames.SensitiveTermsPath}), so the note uses {neutral} instead.");
                output.WriteLine("Tell the Starforge team the real word only if it is not confidential.");
                word = neutral;
            }

            var generic = rule with { Id = "shared-" + Slug(word), Word = word, Paths = null, Reason = null };
            note = TeachNotes.RuleNote(generic, Example(generic));
        }
        else if (notes.Exists(id))
        {
            note = File.ReadAllText(notes.PathOf(id));
        }
        else
        {
            output.WriteLine($"No rule or note '{id}'. './doctor.sh teach-parser list' shows both.");
            return 1;
        }

        var hits = names.Hits(note);
        if (hits.Count > 0)
        {
            output.WriteLine($"Not shared: the note contains {hits.Count} name(s) from your estate or {EstateNames.SensitiveTermsPath}:");
            output.WriteLine("  " + string.Join(", ", hits.Take(10)) + (hits.Count > 10 ? ", …" : string.Empty));
            output.WriteLine(notes.Exists(id) ? $"Edit {notes.PathOf(id)} to remove them, then share again." : "Nothing was written.");
            return 1;
        }

        if (!names.EstateChecked)
        {
            output.WriteLine($"(No estate folder given, so only {EstateNames.SensitiveTermsPath} was checked.)");
        }

        var path = notes.Exists(id) ? notes.PathOf(id) : notes.Write(id, note);
        output.WriteLine($"Wrote {path}. Nothing has been sent.");
        if (!github)
        {
            output.WriteLine("Read it first. Sharing it is your choice: open");
            output.WriteLine($"{IssuesUrl} and paste it, or post it with ./doctor.sh teach-parser share {id} --github");
            return 0;
        }

        if (!canAsk)
        {
            output.WriteLine("Posting asks you to confirm first, so it needs a terminal. Nothing was posted.");
            return 2;
        }

        output.WriteLine();
        output.WriteLine(Indent(note.TrimEnd()));
        output.WriteLine();
        if (Ask($"Post this as a public issue on {TeachNotes.Repository}? [y/N]: ") != "y")
        {
            output.WriteLine("Not posted.");
            return 0;
        }

        var result = (post ?? TeachNotes.PostToGitHub)(path, TeachNotes.Title(note));
        if (result is not { } posted)
        {
            output.WriteLine($"The gh command is not installed. Open {IssuesUrl} and paste the note yourself.");
            return 1;
        }

        output.WriteLine(posted.Exit == 0 ? $"Posted: {posted.Output}" : $"gh could not post it: {posted.Output}");
        return posted.Exit == 0 ? 0 : 1;
    }

    // Whether automatic sending may start: "y" agreed, "r" review each group instead, "none" no terminal to ask on.
    private string AskConsent(TeachScan scan, TeachAiEndpoint ai, TeachRunOptions options)
    {
        if (options.Agree)
        {
            output.WriteLine($"Agreed with --agree: excerpts from these estate folder(s) are sent to {ai.Service} ({ai.Endpoint}) without asking per group.");
            return "y";
        }

        if (!options.CanAsk)
        {
            output.WriteLine($"Teaching sends excerpts to {ai.Service} ({ai.Endpoint}) automatically once you agree for this estate. Nothing was sent.");
            output.WriteLine("Run ./doctor.sh teach-parser in a terminal once to agree (or add --agree), or use --review to decide group by group.");
            return "none";
        }

        var group = scan.Groups[0];
        var missing = scan.Programs.Any(p => group.Programs.Contains(p.Program) && p.MissingCopybooks.Count > 0);
        var prompt = UserPrompt(group, scan.Excerpt(group.Sites[0]), missing);
        output.WriteLine();
        output.WriteLine($"Teaching runs automatically. For each group Starforge sends one excerpt like the one below to {ai.Service}");
        output.WriteLine($"({ai.Endpoint}, model {ai.Model}), checks the AI's rule by reading the whole estate again and saves it");
        output.WriteLine("only when it fixes every place in the group and changes nothing else.");
        output.WriteLine("Names from your code are replaced by W1, W2, …; comments and literal contents are removed.");
        output.WriteLine("It is still your code's structure; your endpoint's own data terms apply.");
        if (options.Consent is { } consent)
        {
            output.WriteLine($"Your answer is kept for these estate folder(s) and this endpoint in {consent.FilePath};");
            output.WriteLine("./doctor.sh teach-parser forget withdraws it.");
        }

        output.WriteLine();
        output.WriteLine("The first group:");
        output.WriteLine(Indent(prompt));
        output.WriteLine();
        return Ask("Send automatically, now and in later runs? [y]es / [r]eview each group / [n]o (default no): ");
    }

    private string WriteGapNote(TeachNotes notes, EstateNames names, TeachGroup group, TeachAnswer answer, string excerpt, TeachJournal? journal)
    {
        var note = TeachNotes.GapNote(Meaning(group.Code), group.Code, names.Mask(answer.Explanation, out var a), names.Mask(excerpt, out var b));
        if (names.Hits(note).Count > 0)
        {
            const string refused = "   No note written for the Starforge team: it would still name something from your estate.";
            output.WriteLine(refused);
            return refused;
        }

        var id = notes.NewGapId(group.Code);
        string path;
        try
        {
            path = notes.Write(id, note);
        }
        catch (Exception ex) when (ex is IOException or UnauthorizedAccessException)
        {
            var failed = $"   No note written for the Starforge team ({ex.Message}).";
            output.WriteLine(failed);
            return failed;
        }

        journal?.Note(id);
        var text = $"   A note for the Starforge team is ready in {path}" + (a + b > 0 ? $" ({a + b} name(s) from your estate masked)" : string.Empty)
            + $". Nothing has been sent; share it only if you want to: ./doctor.sh teach-parser share {id}";
        output.WriteLine(text);
        return text;
    }

    private static string Neutral(string word) => NeutralWord().Replace(word, "SITEWORD", 1);

    [GeneratedRegex("[A-Za-z0-9][A-Za-z0-9-]*")]
    private static partial Regex NeutralWord();

    public static void Save(string rulesPath, DialectRules rules)
    {
        var dir = Path.GetDirectoryName(Path.GetFullPath(rulesPath));
        if (!string.IsNullOrEmpty(dir))
        {
            Directory.CreateDirectory(dir);
        }

        File.WriteAllText(rulesPath, rules.ToJson());
    }

    internal const string SystemPrompt = """
        You help Starforge, a COBOL parser for IBM Enterprise COBOL with CICS, SQL, DL/I and IDMS.
        Starforge could not read the line marked >> in the excerpt. Names chosen by the site were replaced by
        W1, W2, …; literal contents and comments were removed. Decide what the place is.
        Answer with one JSON object and nothing else:
        {"category": "...", "explanation": "...", "rule": {...}}
        Categories:
        - dialect-rule: a site, preprocessor or legacy vendor extension, not standard Enterprise COBOL. rule is:
          * {"kind":"copyAlias"} when the word includes a member the way COPY does;
          * {"kind":"exec"} when EXEC <WORD> ... END-EXEC names a site or vendor EXEC interface;
          * {"kind":"statement","end":"END-<WORD>"} when an explicit END-<WORD> closes the statement;
          * {"kind":"statement","end":"nextStatement"} when the verb has no END- word and stops before the next
            COBOL statement, scope terminator (END-IF, …), ELSE, WHEN or period (for example legacy OS/VS verbs
            such as EXAMINE, TRANSFORM or EXHIBIT, or site verbs used inside IF ... END-IF);
          * {"kind":"statement","end":"period"} when the statement is always the last statement before the
            sentence's period;
          * {"kind":"statement","end":"comment"} when the word introduces a period-terminated comment in the
            PROCEDURE DIVISION (such as OS/VS NOTE) whose text up to the next period is commentary, not code.
          When that word is not the word at the place (for example an earlier statement without a period ran
          into it), add "word" with the word as it appears in the excerpt, such as "W2".
        - source-error: the code is wrong (typo, missing quote, misplaced text, text after a period that already
          ended a NOTE) and would not compile.
        - not-cobol: the file is not a COBOL program (data, JCL, sort control cards, a listing, a definitions file).
        - missing-copybook: the problem comes from a copybook that was not found.
        - parser-gap: valid standard Enterprise COBOL that a COBOL parser should read.
        Omit rule unless the category is dialect-rule. Keep explanation to two plain-language sentences.
        """;

    internal static string UserPrompt(TeachGroup group, string excerpt, bool missingCopybooks)
    {
        var sb = new StringBuilder();
        sb.AppendLine($"Problem: {Meaning(group.Code)} ({group.Code}).");
        sb.AppendLine($"Word at the place: {(group.Word.Length == 0 ? "(none)" : group.Word)}");
        sb.AppendLine($"Places with the same problem and word: {group.Places} in {group.Programs.Count} program(s).");
        sb.AppendLine($"Copybooks missing in these programs: {(missingCopybooks ? "yes" : "no")}.");
        sb.AppendLine("Excerpt:");
        sb.AppendLine(excerpt);
        return sb.ToString().TrimEnd();
    }

    public static TeachAnswer ParseAnswer(string text)
    {
        var start = text.IndexOf('{');
        var end = text.LastIndexOf('}');
        if (start < 0 || end <= start)
        {
            throw new InvalidDataException("no JSON object in the answer");
        }

        try
        {
            using var doc = JsonDocument.Parse(text[start..(end + 1)]);
            var root = doc.RootElement;
            var category = Str(root, "category") ?? throw new InvalidDataException("no category");
            if (!Categories.Contains(category))
            {
                throw new InvalidDataException($"unknown category '{category}'");
            }

            var explanation = (Str(root, "explanation") ?? string.Empty).Trim();
            if (explanation.Length > 400)
            {
                explanation = explanation[..400] + "…";
            }

            string? kind = null, ruleEnd = null, word = null;
            if (root.TryGetProperty("rule", out var rule) && rule.ValueKind == JsonValueKind.Object)
            {
                kind = Str(rule, "kind");
                ruleEnd = Str(rule, "end");
                word = Str(rule, "word");
            }

            return new TeachAnswer(category, explanation, kind, ruleEnd, word);
        }
        catch (JsonException ex)
        {
            throw new InvalidDataException($"the answer is not valid JSON ({ex.Message})");
        }

        static string? Str(JsonElement e, string name)
            => e.TryGetProperty(name, out var p) && p.ValueKind == JsonValueKind.String ? p.GetString() : null;
    }

    // The rule comes from what Starforge found (the word, the files); the AI only chooses the kind and the end.
    // When the place is not where the site word stands (MOVE … TO A without a period, then the site word), the AI may
    // point at the word by its placeholder; it is traced back to a name from this excerpt, never taken as free text.
    internal static DialectRule? Candidate(TeachGroup group, TeachAnswer answer, DialectRules existing,
        IReadOnlyDictionary<string, string>? names = null)
    {
        var reason = answer.Explanation.Length > 200 ? answer.Explanation[..200] + "…" : answer.Explanation;
        var word = RuleWord(group, answer, names);
        DialectRule? rule = answer switch
        {
            { Category: "not-cobol" } when group.WholeFile => new DialectRule("not-programs", DialectRuleKind.NotProgram, Paths: group.Programs, Reason: reason),
            { Category: "dialect-rule", RuleKind: "copyAlias" } when word.Length > 0
                => new DialectRule("copy-" + Slug(word), DialectRuleKind.CopyAlias, word, Reason: reason),
            { Category: "dialect-rule", RuleKind: "exec" } when word.Length > 0
                => new DialectRule("exec-" + Slug(word), DialectRuleKind.Exec, word, Reason: reason),
            { Category: "dialect-rule", RuleKind: "statement" } when word.Length > 0
                => StatementCandidate(word, answer.End, reason),
            _ => null,
        };
        return rule is null ? null : rule with { Id = UniqueId(rule.Id, existing) };
    }

    private static DialectRule StatementCandidate(string word, string? rawEnd, string reason)
    {
        var end = string.IsNullOrWhiteSpace(rawEnd) ? DialectRule.PeriodEnd : rawEnd.Trim();
        var isComment = end.Equals(DialectRule.CommentEnd, StringComparison.OrdinalIgnoreCase)
            || end.Equals("comment-period", StringComparison.OrdinalIgnoreCase)
            || end.Equals("commentPeriod", StringComparison.OrdinalIgnoreCase);
        return new DialectRule(
            "stmt-" + Slug(word),
            DialectRuleKind.Statement,
            word,
            isComment ? DialectRule.CommentEnd : end,
            isComment ? StatementEffects.None : StatementEffects.Unknown,
            Reason: reason);
    }

    private static string RuleWord(TeachGroup group, TeachAnswer answer, IReadOnlyDictionary<string, string>? names)
    {
        var named = answer.Word?.Trim();
        if (string.IsNullOrEmpty(named) || named.Equals(group.Word, StringComparison.OrdinalIgnoreCase))
        {
            return group.Word.Contains('\'') || group.Word.Contains('"') ? string.Empty : group.Word;
        }

        return names?.FirstOrDefault(n => n.Value.Equals(named, StringComparison.OrdinalIgnoreCase)).Key?.ToUpperInvariant() ?? string.Empty;
    }

    private string NoRuleAdvice(TeachAnswer answer, IReadOnlyList<TeachProgram> missing) => answer.Category switch
    {
        "source-error" => "   This looks like an error in your code. Fix the source; no rule is saved.",
        "missing-copybook" => missing.Count > 0
            ? $"   Add the missing copybook(s) ({string.Join(", ", missing.SelectMany(p => p.MissingCopybooks).Distinct().Take(5))}) to the estate and scan again."
            : "   Add the missing copybook(s) to the estate and scan again.",
        "not-cobol" => "   Only files that fail at their very first line can be marked as not programs; this one reads partly as COBOL. Nothing saved.",
        "parser-gap" => "   This looks like standard COBOL that Starforge should read. No rule is saved; the Starforge team can add it.",
        "dialect-rule" => "   The AI did not point at a word from this place that a rule can name. Nothing saved.",
        _ => "   The answer did not include a rule Starforge can use. Nothing saved.",
    };

    private void WriteSummary(TeachScan scan, string rulesPath)
    {
        var places = scan.Groups.Sum(g => g.Places);
        output.WriteLine($"Starforge read {scan.Programs.Count} program(s)"
            + (scan.Excluded.Count > 0 ? $", {scan.Excluded.Count} excluded as not programs" : string.Empty)
            + (scan.Rules.IsEmpty ? ", no taught rules." : $", {scan.Rules.Rules.Count} taught rule(s) from {rulesPath}."));
        if (scan.PreprocessorSites.Count > 0)
        {
            var preprocPrograms = scan.PreprocessorSites.Select(s => s.Program).Distinct(StringComparer.Ordinal).Count();
            output.WriteLine($"Preprocessor / library directive issues: {scan.PreprocessorSites.Count} place(s) in {preprocPrograms} program(s) (not COBOL syntax — preprocess source first, not sent to teach-parser).");
        }

        if (scan.Groups.Count == 0)
        {
            if (scan.PreprocessorSites.Count == 0)
            {
                output.WriteLine("It read every place in every program.");
            }

            return;
        }

        output.WriteLine($"Places it could not read: {places} in {scan.Groups.Count} group(s).");
        foreach (var g in scan.Groups)
        {
            output.WriteLine($"  {Label(g),-24} {g.Places,4} place(s) in {g.Programs.Count} program(s) — {Meaning(g.Code)}");
        }

        var missing = scan.Programs.Count(p => p.Sites.Count > 0 && p.MissingCopybooks.Count > 0);
        if (missing > 0)
        {
            output.WriteLine($"{missing} of these program(s) also miss copybooks; some places may come from those.");
        }
    }

    private void WriteVerification(TeachVerification check, TeachGroup group)
    {
        output.WriteLine($"   Fixes {check.Fixed} of {group.Places} place(s)."
            + (check.Excluded > 0 ? $" Excludes {check.Excluded} file(s) as not programs." : string.Empty));
        if (check.Remaining.Count > 0)
        {
            output.WriteLine($"   Still not read: {check.Remaining.Count} (first: {check.Remaining[0].File} line {check.Remaining[0].Line}, {check.Remaining[0].Code}).");
        }

        if (check.NewSites.Count > 0)
        {
            output.WriteLine($"   New problems: {check.NewSites.Count} (first: {check.NewSites[0].File} line {check.NewSites[0].Line}, {check.NewSites[0].Code}).");
        }

        if (check.UsesElsewhere.Count > 0)
        {
            output.WriteLine($"   Changes code Starforge already read: {check.UsesElsewhere.Count} place(s) (first: {check.UsesElsewhere[0].File} line {check.UsesElsewhere[0].Line}).");
        }

        if (check.Passed)
        {
            output.WriteLine("   Nothing else changed.");
        }
    }

    private string Ask(string question)
    {
        output.Write(question);
        output.Flush();
        var line = input.ReadLine();
        if (line is null)
        {
            output.WriteLine();
            return "q";
        }

        return line.Trim().ToLowerInvariant() switch
        {
            "y" or "yes" => "y",
            "n" or "no" => "n",
            "q" or "quit" => "q",
            "u" or "unsure" => "u",
            "s" or "skip" => "s",
            "r" or "review" => "r",
            _ => string.Empty,
        };
    }

    private static string Label(TeachGroup g)
        => g.WholeFile ? "(whole file) " + g.Word
            : g.Code == "exec-unknown-kind" && g.Word.Length > 0 ? "EXEC " + g.Word
            : g.Word.Length == 0 ? "(no word)" : g.Word;

    private static string Describe(DialectRule r) => r.Kind switch
    {
        DialectRuleKind.CopyAlias => $"{r.Word} includes a member like COPY",
        DialectRuleKind.Exec => $"EXEC {r.Word} ... END-EXEC is a site EXEC interface, effects {(r.Effects == StatementEffects.None ? "none" : "unknown")}",
        DialectRuleKind.Statement when r.End == DialectRule.CommentEnd => $"{r.Word} starts a comment ending at the period, effects none",
        DialectRuleKind.Statement when r.End == DialectRule.NextStatementEnd => $"{r.Word} is a site statement ending before the next statement or period, effects {(r.Effects == StatementEffects.None ? "none" : "unknown")}",
        DialectRuleKind.Statement => $"{r.Word} is a site statement ending at {(r.End == DialectRule.PeriodEnd ? "the period" : r.End)}, effects {(r.Effects == StatementEffects.None ? "none" : "unknown")}",
        _ => $"{r.PathList.Count} file(s) are not programs",
    };

    private static string Indent(string text) => string.Join("\n", text.Split('\n').Select(l => "   │ " + l.TrimEnd('\r')));

    internal static string Slug(string word)
    {
        var slug = Regex.Replace(word.ToLowerInvariant(), "[^a-z0-9]+", "-").Trim('-');
        return slug.Length == 0 ? "word" : slug.Length > 30 ? slug[..30].TrimEnd('-') : slug;
    }

    private static string UniqueId(string id, DialectRules existing)
    {
        var taken = existing.Rules.Select(r => r.Id).ToHashSet(StringComparer.Ordinal);
        var candidate = id;
        for (var n = 2; taken.Contains(candidate); n++)
        {
            candidate = $"{id}-{n}";
        }

        return candidate;
    }

    private static IEnumerable<string> Example(DialectRule rule)
    {
        string A(string t) => "       " + t;
        string B(string t) => "           " + t;
        if (rule.Kind == DialectRuleKind.CopyAlias)
        {
            return
            [
                "EXAMPLE.cbl:",
                A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. EXAMPLE."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
                A($"{rule.Word} EXAMPLEC"), A("PROCEDURE DIVISION."), B("MOVE 1 TO EX-ID."), B("GOBACK."),
                "EXAMPLEC.cpy:",
                A("01  EX-REC."), B("05  EX-ID PIC 9(4)."),
            ];
        }

        if (rule.Kind == DialectRuleKind.Exec)
        {
            return
            [
                "EXAMPLE.cbl:",
                A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. EXAMPLE."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
                A("01  EX-FIELD PIC X(8)."), A("PROCEDURE DIVISION."), B($"EXEC {rule.Word} EX-FIELD END-EXEC."), B("GOBACK."),
            ];
        }

        var end = rule.End is DialectRule.PeriodEnd or DialectRule.NextStatementEnd or DialectRule.CommentEnd ? "." : " " + rule.End + ".";
        return
        [
            "EXAMPLE.cbl:",
            A("IDENTIFICATION DIVISION."), A("PROGRAM-ID. EXAMPLE."), A("DATA DIVISION."), A("WORKING-STORAGE SECTION."),
            A("01  EX-FIELD PIC X(8)."), A("PROCEDURE DIVISION."), B($"{rule.Word} EX-FIELD{end}"), B("GOBACK."),
        ];
    }
}

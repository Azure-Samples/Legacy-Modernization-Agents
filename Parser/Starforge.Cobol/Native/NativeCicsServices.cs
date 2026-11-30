using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using Starforge.Cobol.Exec;

namespace Starforge.Cobol.Native;

// CICS commands that need no CSD definition: named counters, terminal RECEIVE without a map, HANDLE AID,
// containers on the current channel, and interval START of a defined transaction.
internal sealed partial class NativeCics
{
    private static readonly Dictionary<string, bool> CommonOptions = new() { ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false };

    // Each verb's named counter options beyond COUNTER/DCOUNTER, POOL and NOSUSPEND; WRAP and REDUCE take no operand.
    private static readonly Dictionary<string, string[]> CounterOptions = new()
    {
        ["DEFINE"] = ["VALUE", "MINIMUM", "MAXIMUM"],
        ["GET"] = ["VALUE", "INCREMENT", "REDUCE", "WRAP", "COMPAREMIN", "COMPAREMAX"],
        ["QUERY"] = ["VALUE", "MINIMUM", "MAXIMUM"],
        ["UPDATE"] = ["VALUE", "COMPAREMIN", "COMPAREMAX"],
        ["REWIND"] = [],
        ["DELETE"] = [],
    };

    private static readonly HashSet<string> AidKeys =
    [
        "ANYKEY", "CLEAR", "CLRPARTN", "ENTER", "LIGHTPEN", "OPERID", "PA1", "PA2", "PA3", "TRIGGER",
        .. Enumerable.Range(1, 24).Select(n => "PF" + n.ToString(System.Globalization.CultureInfo.InvariantCulture)),
    ];

    private static readonly Dictionary<string, bool> ReceiveOptions = new()
    {
        ["INTO"] = true, ["SET"] = true, ["LENGTH"] = true, ["FLENGTH"] = true, ["MAXLENGTH"] = true, ["MAXFLENGTH"] = true,
        ["NOTRUNCATE"] = false, ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
    };

    private static readonly Dictionary<string, bool> StartOptions = new()
    {
        ["TRANSID"] = true, ["INTERVAL"] = true, ["TIME"] = true, ["AFTER"] = false, ["AT"] = false, ["HOURS"] = true,
        ["MINUTES"] = true, ["SECONDS"] = true, ["RESP"] = true, ["RESP2"] = true, ["NOHANDLE"] = false,
    };

    // BTS containers belong to an activity or process, not to a channel.
    private static readonly string[] BtsContainerOptions = ["ACTIVITY", "ACQACTIVITY", "PROCESS", "ACQPROCESS"];

    // Every option is in the table, appears once, and has an operand exactly when the table says so.
    private static bool OptionsMatch(Command command, IReadOnlyDictionary<string, bool> allowed) =>
        command.Options.All(o => allowed.TryGetValue(o.Name, out var operand) && operand == (o.Argument is not null))
        && command.Names.Distinct().Count() == command.Names.Count;

    // A named counter lives in a coupling facility pool and is created by DEFINE, so no CSD definition is needed.
    private JsonObject Counter(Command command)
    {
        var allowed = new Dictionary<string, bool>(CommonOptions) { ["COUNTER"] = true, ["DCOUNTER"] = true, ["POOL"] = true, ["NOSUSPEND"] = false };
        foreach (var name in CounterOptions[command.Verb])
        {
            allowed[name] = name is not ("WRAP" or "REDUCE");
        }

        var names = command.Options.Where(o => o.Name is "COUNTER" or "DCOUNTER").ToList();
        // IBM: GET and UPDATE return or set VALUE; DEFINE with MINIMUM needs VALUE.
        if (!OptionsMatch(command, allowed) || names.Count != 1
            || command.Verb is "GET" or "UPDATE" && !command.Names.Contains("VALUE")
            || command.Verb == "DEFINE" && command.Names.Contains("MINIMUM") && !command.Names.Contains("VALUE"))
        {
            throw new Problem("counter-options");
        }

        var (counter, proof) = CounterName(command, names[0], 16);
        var pools = command.All("POOL");
        JsonObject pool = new() { ["selection"] = "default" };
        if (pools.Count == 1)
        {
            var (poolName, poolProof) = CounterName(command, pools[0], 8);
            pool = new JsonObject { ["selection"] = "named", ["name"] = poolName, ["targetResolution"] = poolProof };
        }

        return new JsonObject
        {
            ["kind"] = "CICS_COUNTER",
            ["name"] = counter,
            ["counterType"] = names[0].Name,
            ["definitionScope"] = "cics-named-counter-server",
            ["pool"] = pool,
            ["targetResolution"] = proof,
        };
    }

    // A counter or pool name: a literal, a read-only constant, or a data item the program fills at run time.
    private (string Value, JsonObject Proof) CounterName(Command command, Option option, int maximum)
    {
        var argument = option.Argument!;
        if (argument.Kind == ExecArgumentKind.Literal
            || argument.Kind == ExecArgumentKind.DataRef && NameR().IsMatch(argument.Text) && ConstantValue(command.Unit, argument.Text, 1, maximum) is not null)
        {
            var (value, proof) = Name(command, option, 1, maximum);
            return CounterNameR().IsMatch(value) ? (value, proof) : throw new Problem("counter-name:" + option.Name);
        }

        if (argument.Kind != ExecArgumentKind.DataRef)
        {
            throw new Problem("operand:" + option.Name);
        }

        var words = Words(option.Node["children"]![1]).ToList();
        var operand = string.Concat(words.Skip(1).Take(words.Count - 2)).ToUpperInvariant();
        return (operand, new JsonObject { ["kind"] = "runtime-data-item", ["operand"] = operand });
    }

    // HANDLE AID key[(label)]...: a key without a label ignores that key. IBM allows at most 16 keys per command.
    private static void Aid(Command command)
    {
        var keys = command.Names.Skip(1).ToList();
        if (keys.Count is 0 or > 16 || keys.Distinct().Count() != keys.Count || !keys.All(AidKeys.Contains))
        {
            throw new Problem("aid-options");
        }
    }

    // RECEIVE without MAP reads raw terminal input: INTO or SET pairs with LENGTH or FLENGTH; both may be absent.
    private static void Receive(Command command)
    {
        var areas = command.Names.Count(n => n is "INTO" or "SET");
        if (!OptionsMatch(command, ReceiveOptions) || areas > 1
            || command.Names.Count(n => n is "LENGTH" or "FLENGTH") != areas
            || command.Names.Count(n => n is "MAXLENGTH" or "MAXFLENGTH") > areas
            || command.Names.Contains("NOTRUNCATE") && areas == 0)
        {
            throw new Problem("receive-options");
        }
    }

    // GET/PUT CONTAINER: CHANNEL names the channel; without it CICS uses the program's current channel.
    private static void Container(Command command)
    {
        if (command.All("CONTAINER") is not [{ Argument: not null }] || command.All("CHANNEL").Count > 1
            || command.Names.Any(BtsContainerOptions.Contains))
        {
            throw new Problem("container-options");
        }
    }

    // START TRANSID starts the transaction's program as a separate task after an interval or at a time.
    private JsonObject Start(Command command)
    {
        var timing = command.Names.Count(n => n is "INTERVAL" or "TIME" or "AFTER" or "AT");
        var parts = command.Names.Count(n => n is "HOURS" or "MINUTES" or "SECONDS");
        if (!OptionsMatch(command, StartOptions) || timing > 1
            || (command.Names.Contains("AFTER") || command.Names.Contains("AT")) != (parts > 0))
        {
            throw new Problem("start-options");
        }

        var (name, proof) = Name(command, command.Single("TRANSID"), 4, 4);
        var binding = Transaction(name, proof);
        binding["controlEffect"] = "interval-start";
        command.Started.Add((string)binding["programBinding"]!["name"]!);
        return binding;
    }

    [GeneratedRegex("^[A-Z@$#][A-Z0-9@$#_]*$")]
    private static partial Regex CounterNameR();
}

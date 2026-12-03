// Generated runtime support for CICS temporary storage queues, transient data queues and named
// counters. Without it the model invented its own store for these commands, such as a Redis client
// the generated project does not include, and the build failed. The types are written with the
// call-target interfaces when the converted code uses them, and the prompt names them for every
// program whose verified evidence has such a command.

namespace CobolToQuarkusMigration.Helpers;

using System.Globalization;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using CobolToQuarkusMigration.Models;

public enum CicsRuntimeService { TsQueue, TdQueue, Counter }

public static class CicsRuntimeServices
{
    public const string ConditionType = "CicsConditionException";

    private static readonly Dictionary<CicsRuntimeService, string[]> Types = new()
    {
        [CicsRuntimeService.TsQueue] = ["ICicsTsQueueService", "CicsTsItem", "InMemoryCicsTsQueueService"],
        [CicsRuntimeService.TdQueue] = ["ICicsTdQueueService", "InMemoryCicsTdQueueService"],
        [CicsRuntimeService.Counter] = ["ICicsCounterService", "CicsCounterValue", "InMemoryCicsCounterService"],
    };

    private static readonly Dictionary<string, CicsRuntimeService> BindingKinds = new(StringComparer.Ordinal)
    {
        ["CICS_TSQUEUE"] = CicsRuntimeService.TsQueue,
        ["CICS_TDQUEUE"] = CicsRuntimeService.TdQueue,
        ["CICS_COUNTER"] = CicsRuntimeService.Counter,
    };

    private static readonly Regex UsedName = new(
        @"\b(?:" + string.Join("|", Types.Values.SelectMany(names => names)) + @")\b", RegexOptions.Compiled);

    /// <summary>Every type name the runtime can generate, for telling generated files from converted ones.</summary>
    public static IReadOnlyList<string> AllTypeNames { get; } =
        Types.Values.SelectMany(names => names).Prepend(ConditionType).ToList();

    /// <summary>The type names written for the given services; the condition type comes with any of them.</summary>
    public static IReadOnlyList<string> TypeNames(IReadOnlyCollection<CicsRuntimeService>? services) =>
        services is null || services.Count == 0 ? []
            : Ordered(services).SelectMany(service => Types[service]).Prepend(ConditionType).ToList();

    /// <summary>The services the given converted sources refer to by name.</summary>
    public static IReadOnlyList<CicsRuntimeService> Detect(IEnumerable<string> sourceTexts)
    {
        var found = new HashSet<CicsRuntimeService>();
        foreach (var text in sourceTexts)
            foreach (Match match in UsedName.Matches(text))
                found.Add(Types.First(pair => pair.Value.Contains(match.Value)).Key);
        return Ordered(found);
    }

    /// <summary>The services one program's own verified EXEC CICS statements bind to.</summary>
    public static IReadOnlyList<CicsRuntimeService> Required(
        IEnumerable<RuntimeImplementationRequirement> requirements, string program)
    {
        var found = new HashSet<CicsRuntimeService>();
        var identity = program.Replace('\\', '/');
        foreach (var requirement in requirements)
        {
            if (requirement.Kind != "EXEC_CICS"
                || !string.Equals(requirement.Program.Replace('\\', '/'), identity, StringComparison.OrdinalIgnoreCase)
                || requirement.Evidence.ValueKind != JsonValueKind.Object
                || !requirement.Evidence.TryGetProperty("resourceBindings", out var bindings)
                || bindings.ValueKind != JsonValueKind.Array) continue;
            foreach (var binding in bindings.EnumerateArray())
                if (binding.ValueKind == JsonValueKind.Object && binding.TryGetProperty("kind", out var kind)
                    && kind.ValueKind == JsonValueKind.String && BindingKinds.TryGetValue(kind.GetString()!, out var service))
                    found.Add(service);
        }
        return Ordered(found);
    }

    private static List<CicsRuntimeService> Ordered(IEnumerable<CicsRuntimeService> services) =>
        services.Distinct().Order().ToList();

    /// <summary>The converter prompt section naming the generated types; empty when the program uses none.</summary>
    public static string PromptBlock(IReadOnlyCollection<CicsRuntimeService> services, string targetLanguage)
    {
        if (services.Count == 0) return "";
        var csharp = ConversionNamespacePolicy.IsCSharp(targetLanguage);
        var sb = new StringBuilder();
        foreach (var service in Ordered(services))
        {
            sb.AppendLine(CultureInfo.InvariantCulture, $"  {Title(service)}: {Types[service][0]} (default {Types[service][^1]})");
            foreach (var line in Signatures(service, csharp))
                sb.AppendLine(CultureInfo.InvariantCulture, $"      {line}");
        }
        return Environment.NewLine + PromptLoader.LoadSectionValidated("RektContext", "CicsRuntimeServices",
            new Dictionary<string, string>
            {
                ["SharedNamespace"] = ConversionNamespacePolicy.ForSharedTypes(targetLanguage),
                ["Services"] = sb.ToString().TrimEnd(),
                ["Condition"] = ConditionType,
                ["Resp"] = csharp ? "Resp" : "getResp()",
                ["Inject"] = csharp ? "constructor injection" : "@Inject",
            });
    }

    private static string Title(CicsRuntimeService service) => service switch
    {
        CicsRuntimeService.TsQueue => "WRITEQ TS, READQ TS, DELETEQ TS",
        CicsRuntimeService.TdQueue => "WRITEQ TD",
        _ => "DEFINE, GET, QUERY, UPDATE, REWIND, DELETE COUNTER/DCOUNTER",
    };

    private static IEnumerable<string> Signatures(CicsRuntimeService service, bool csharp) => (service, csharp) switch
    {
        (CicsRuntimeService.TsQueue, false) =>
        [
            "int write(String queue, String record)   // returns the item number",
            "void rewrite(String queue, int item, String record)",
            "CicsTsItem read(String queue, int item)   // record(), numItems()",
            "CicsTsItem readNext(String queue)",
            "void delete(String queue)",
        ],
        (CicsRuntimeService.TsQueue, true) =>
        [
            "int Write(string queue, string record)   // returns the item number",
            "void Rewrite(string queue, int item, string record)",
            "CicsTsItem Read(string queue, int item)   // Record, NumItems",
            "CicsTsItem ReadNext(string queue)",
            "void Delete(string queue)",
        ],
        (CicsRuntimeService.TdQueue, false) => ["void write(String queue, String record)"],
        (CicsRuntimeService.TdQueue, true) => ["void Write(string queue, string record)"],
        (_, false) =>
        [
            "void define(String pool, String counter, long value, long minimum, long maximum)",
            "long get(String pool, String counter, long increment, boolean reduce, boolean wrap, Long compareMin, Long compareMax)",
            "long get(String pool, String counter)   // increment 1",
            "CicsCounterValue query(String pool, String counter)   // value(), minimum(), maximum()",
            "void update(String pool, String counter, long value, Long compareMin, Long compareMax)",
            "void rewind(String pool, String counter)",
            "void delete(String pool, String counter)",
            "constants FULLWORD_MAXIMUM (COUNTER) and DOUBLEWORD_MAXIMUM (DCOUNTER) are the default maximums",
        ],
        (_, true) =>
        [
            "void Define(string pool, string counter, long value, long minimum, long maximum)",
            "long Get(string pool, string counter, long increment = 1, bool reduce = false, bool wrap = false, long? compareMin = null, long? compareMax = null)",
            "CicsCounterValue Query(string pool, string counter)   // Value, Minimum, Maximum",
            "void Update(string pool, string counter, long value, long? compareMin = null, long? compareMax = null)",
            "void Rewind(string pool, string counter)",
            "void Delete(string pool, string counter)",
            "constants FullwordMaximum (COUNTER) and DoublewordMaximum (DCOUNTER) are the default maximums",
        ],
    };

    /// <summary>One Java source per type, keyed by file name.</summary>
    public static IReadOnlyDictionary<string, string> RenderJava(string sharedPackage, IReadOnlyCollection<CicsRuntimeService>? services)
    {
        var files = new Dictionary<string, string>(StringComparer.Ordinal);
        if (services is null || services.Count == 0) return files;
        files[ConditionType + ".java"] = Java(sharedPackage, [], JavaCondition);
        foreach (var service in Ordered(services))
        {
            switch (service)
            {
                case CicsRuntimeService.TsQueue:
                    files["ICicsTsQueueService.java"] = Java(sharedPackage, [], JavaTsInterface);
                    files["CicsTsItem.java"] = Java(sharedPackage, [], "public record CicsTsItem(String record, int numItems) {\n}\n");
                    files["InMemoryCicsTsQueueService.java"] = Java(sharedPackage, JavaImplImports, JavaTsMemory);
                    break;
                case CicsRuntimeService.TdQueue:
                    files["ICicsTdQueueService.java"] = Java(sharedPackage, [], JavaTdInterface);
                    files["InMemoryCicsTdQueueService.java"] = Java(sharedPackage, JavaImplImports, JavaTdMemory);
                    break;
                case CicsRuntimeService.Counter:
                    files["ICicsCounterService.java"] = Java(sharedPackage, [], JavaCounterInterface);
                    files["CicsCounterValue.java"] = Java(sharedPackage, [], "public record CicsCounterValue(long value, long minimum, long maximum) {\n}\n");
                    files["InMemoryCicsCounterService.java"] = Java(sharedPackage, JavaImplImports, JavaCounterMemory);
                    break;
            }
        }
        return files;
    }

    /// <summary>The C# types, written inside the shared namespace block of the call-target contracts file.</summary>
    public static void RenderCSharp(StringBuilder sb, IReadOnlyCollection<CicsRuntimeService>? services)
    {
        if (services is null || services.Count == 0) return;
        Indent(sb, Header + CSharpCondition);
        foreach (var service in Ordered(services))
            Indent(sb, service switch
            {
                CicsRuntimeService.TsQueue => CSharpTs,
                CicsRuntimeService.TdQueue => CSharpTd,
                _ => CSharpCounter,
            });
    }

    private static void Indent(StringBuilder sb, string code)
    {
        foreach (var line in code.TrimEnd().Split('\n'))
            sb.AppendLine(line.Length == 0 ? "" : "    " + line);
        sb.AppendLine();
    }

    private const string Header =
        "// Generated CICS runtime support; regenerated with the build scaffolding, declarations of these names elsewhere are removed.\n" +
        "// The in-memory defaults keep data in one process. Running more than one instance needs a shared store\n" +
        "// (a database or a cache) behind the same interface: see docs/platform-replacement-contracts.md.\n";

    private static readonly string[] JavaImplImports =
        ["jakarta.inject.Named", "jakarta.inject.Singleton", "java.util.ArrayList", "java.util.HashMap", "java.util.List", "java.util.Map"];

    private static string Java(string sharedPackage, IReadOnlyList<string> imports, string body)
    {
        var sb = new StringBuilder(Header);
        sb.Append("package ").Append(sharedPackage).Append(";\n\n");
        foreach (var import in imports.Where(i => body.Contains(i[(i.LastIndexOf('.') + 1)..], StringComparison.Ordinal)))
            sb.Append("import ").Append(import).Append(";\n");
        if (imports.Count > 0) sb.Append('\n');
        return sb.Append(body).ToString();
    }

    private const string JavaCondition = """
        // A CICS exception condition. With RESP the caller stores getResp(); without it the condition propagates.
        public class CicsConditionException extends RuntimeException {
            private static final long serialVersionUID = 1L;
            public static final int NORMAL = 0;
            public static final int INVREQ = 16;
            public static final int LENGERR = 22;
            public static final int ITEMERR = 26;
            public static final int QIDERR = 44;
            public static final int SUPPRESSED = 72;

            private final String condition;
            private final int resp;
            private final int resp2;

            public CicsConditionException(String condition, int resp, int resp2) {
                super(condition + " (RESP " + resp + ", RESP2 " + resp2 + ")");
                this.condition = condition;
                this.resp = resp;
                this.resp2 = resp2;
            }

            public String getCondition() { return condition; }
            public int getResp() { return resp; }
            public int getResp2() { return resp2; }
        }

        """;

    private const string JavaTsInterface = """
        // CICS temporary storage queues. A queue is created by its first write; names ignore trailing spaces.
        // A record is the character image of the FROM area. Items are numbered from 1.
        public interface ICicsTsQueueService {
            // WRITEQ TS: appends the record and returns its item number.
            int write(String queue, String record);
            // WRITEQ TS ITEM REWRITE: replaces an item. QIDERR or ITEMERR when it does not exist.
            void rewrite(String queue, int item, String record);
            // READQ TS ITEM: reads one item. QIDERR or ITEMERR when it does not exist.
            CicsTsItem read(String queue, int item);
            // READQ TS NEXT: reads the item after the last one read from the queue by any caller.
            CicsTsItem readNext(String queue);
            // DELETEQ TS: removes the whole queue. QIDERR when it does not exist.
            void delete(String queue);
        }

        """;

    private const string JavaTsMemory = """
        // Default queue store for one instance, safe for concurrent callers.
        @Named
        @Singleton
        public class InMemoryCicsTsQueueService implements ICicsTsQueueService {
            private static final int MAX_ITEMS = 32767;
            private static final int MAX_LENGTH = 32763;

            private static final class Queue {
                final List<String> items = new ArrayList<>();
                int lastRead;
            }

            private final Map<String, Queue> queues = new HashMap<>();

            @Override
            public synchronized int write(String queue, String record) {
                checkLength(record);
                Queue q = queues.computeIfAbsent(key(queue), name -> new Queue());
                if (q.items.size() >= MAX_ITEMS) throw new CicsConditionException("ITEMERR", CicsConditionException.ITEMERR, 0);
                q.items.add(record);
                return q.items.size();
            }

            @Override
            public synchronized void rewrite(String queue, int item, String record) {
                checkLength(record);
                Queue q = existing(queue);
                checkItem(q, item);
                q.items.set(item - 1, record);
            }

            @Override
            public synchronized CicsTsItem read(String queue, int item) {
                Queue q = existing(queue);
                checkItem(q, item);
                q.lastRead = item;
                return new CicsTsItem(q.items.get(item - 1), q.items.size());
            }

            @Override
            public synchronized CicsTsItem readNext(String queue) {
                return read(queue, existing(queue).lastRead + 1);
            }

            @Override
            public synchronized void delete(String queue) {
                if (queues.remove(key(queue)) == null) throw new CicsConditionException("QIDERR", CicsConditionException.QIDERR, 0);
            }

            private Queue existing(String queue) {
                Queue q = queues.get(key(queue));
                if (q == null) throw new CicsConditionException("QIDERR", CicsConditionException.QIDERR, 0);
                return q;
            }

            private static void checkItem(Queue q, int item) {
                if (item < 1 || item > q.items.size()) throw new CicsConditionException("ITEMERR", CicsConditionException.ITEMERR, 0);
            }

            private static void checkLength(String record) {
                if (record == null || record.isEmpty() || record.length() > MAX_LENGTH)
                    throw new CicsConditionException("LENGERR", CicsConditionException.LENGERR, 0);
            }

            private static String key(String queue) {
                return queue == null ? "" : queue.stripTrailing();
            }
        }

        """;

    private const string JavaTdInterface = """
        // CICS transient data queues. The queue is defined in the CSD or supplied by CICS (CSMT and others).
        public interface ICicsTdQueueService {
            // WRITEQ TD: writes one record, the character image of the FROM area.
            void write(String queue, String record);
        }

        """;

    private const string JavaTdMemory = """
        // Default destination for one instance: keeps each queue's records in order, safe for concurrent callers.
        @Named
        @Singleton
        public class InMemoryCicsTdQueueService implements ICicsTdQueueService {
            private final Map<String, List<String>> queues = new HashMap<>();

            @Override
            public synchronized void write(String queue, String record) {
                queues.computeIfAbsent(queue == null ? "" : queue.stripTrailing(), name -> new ArrayList<>()).add(record);
            }

            // The records written to a queue so far, oldest first.
            public synchronized List<String> records(String queue) {
                return List.copyOf(queues.getOrDefault(queue == null ? "" : queue.stripTrailing(), List.of()));
            }
        }

        """;

    private const string JavaCounterInterface = """
        // CICS named counters. A blank or null pool is the default pool; names ignore trailing spaces.
        // A missing counter raises INVREQ (RESP2 201) and a counter at its limit SUPPRESSED (RESP2 101).
        public interface ICicsCounterService {
            long FULLWORD_MAXIMUM = 0x7FFFFFFFL;
            long DOUBLEWORD_MAXIMUM = Long.MAX_VALUE - 1;

            // DEFINE COUNTER: IBM's defaults are value 0, minimum 0 and the maximum for the counter type.
            void define(String pool, String counter, long value, long minimum, long maximum);
            // GET COUNTER: returns the current value, then adds the increment.
            long get(String pool, String counter, long increment, boolean reduce, boolean wrap, Long compareMin, Long compareMax);
            default long get(String pool, String counter) {
                return get(pool, counter, 1, false, false, null, null);
            }
            // QUERY COUNTER: value, minimum and maximum, unchanged.
            CicsCounterValue query(String pool, String counter);
            // UPDATE COUNTER: sets the current value.
            void update(String pool, String counter, long value, Long compareMin, Long compareMax);
            default void update(String pool, String counter, long value) {
                update(pool, counter, value, null, null);
            }
            // REWIND COUNTER: resets a counter at its limit to its minimum.
            void rewind(String pool, String counter);
            // DELETE COUNTER
            void delete(String pool, String counter);
        }

        """;

    private const string JavaCounterMemory = """
        // Default counter store for one instance, safe for concurrent callers.
        @Named
        @Singleton
        public class InMemoryCicsCounterService implements ICicsCounterService {
            private static final class Counter {
                long value;
                final long minimum;
                final long maximum;

                Counter(long value, long minimum, long maximum) {
                    this.value = value;
                    this.minimum = minimum;
                    this.maximum = maximum;
                }
            }

            private final Map<String, Counter> counters = new HashMap<>();

            @Override
            public synchronized void define(String pool, String counter, long value, long minimum, long maximum) {
                if (minimum > maximum || minimum < 0) throw invalid(407);
                if (value < minimum || value > maximum + 1) throw invalid(406);
                if (counters.putIfAbsent(key(pool, counter), new Counter(value, minimum, maximum)) != null) throw invalid(202);
            }

            @Override
            public synchronized long get(String pool, String counter, long increment, boolean reduce, boolean wrap,
                    Long compareMin, Long compareMax) {
                Counter c = existing(pool, counter);
                if (increment < 0 || increment > c.maximum - c.minimum + 1) throw invalid(406);
                if (!inRange(c.value, compareMin, compareMax)) throw suppressed(103);
                if (c.value > c.maximum) {
                    if (!wrap) throw suppressed(101);
                    c.value = c.minimum;
                }
                long assigned = c.value;
                if (increment > c.maximum - c.value + 1) {
                    if (reduce) {
                        c.value = c.maximum + 1;
                        return assigned;
                    }
                    if (!wrap) throw suppressed(101);
                    assigned = c.minimum;
                }
                c.value = assigned + increment;
                return assigned;
            }

            @Override
            public synchronized CicsCounterValue query(String pool, String counter) {
                Counter c = existing(pool, counter);
                return new CicsCounterValue(c.value, c.minimum, c.maximum);
            }

            @Override
            public synchronized void update(String pool, String counter, long value, Long compareMin, Long compareMax) {
                Counter c = existing(pool, counter);
                if (!inRange(c.value, compareMin, compareMax)) throw suppressed(103);
                if (value < c.minimum || value > c.maximum + 1) throw invalid(406);
                c.value = value;
            }

            @Override
            public synchronized void rewind(String pool, String counter) {
                Counter c = existing(pool, counter);
                if (c.value <= c.maximum) throw suppressed(102);
                c.value = c.minimum;
            }

            @Override
            public synchronized void delete(String pool, String counter) {
                if (counters.remove(key(pool, counter)) == null) throw invalid(201);
            }

            private Counter existing(String pool, String counter) {
                Counter c = counters.get(key(pool, counter));
                if (c == null) throw invalid(201);
                return c;
            }

            private static boolean inRange(long value, Long min, Long max) {
                if (min != null && max != null && max < min) return value >= min || value <= max;
                return (min == null || value >= min) && (max == null || value <= max);
            }

            private static String key(String pool, String counter) {
                return (pool == null ? "" : pool.strip()) + "\u0000" + (counter == null ? "" : counter.stripTrailing());
            }

            private static CicsConditionException invalid(int resp2) {
                return new CicsConditionException("INVREQ", CicsConditionException.INVREQ, resp2);
            }

            private static CicsConditionException suppressed(int resp2) {
                return new CicsConditionException("SUPPRESSED", CicsConditionException.SUPPRESSED, resp2);
            }
        }

        """;

    private const string CSharpCondition = """
        // A CICS exception condition. With RESP the caller stores Resp; without it the condition propagates.
        public class CicsConditionException : System.Exception
        {
            public const int Normal = 0;
            public const int Invreq = 16;
            public const int Lengerr = 22;
            public const int Itemerr = 26;
            public const int Qiderr = 44;
            public const int Suppressed = 72;

            public CicsConditionException(string condition, int resp, int resp2)
                : base($"{condition} (RESP {resp}, RESP2 {resp2})")
            {
                Condition = condition;
                Resp = resp;
                Resp2 = resp2;
            }

            public string Condition { get; }
            public int Resp { get; }
            public int Resp2 { get; }
        }
        """;

    private const string CSharpTs = """
        // CICS temporary storage queues. A queue is created by its first write; names ignore trailing spaces.
        // A record is the character image of the FROM area. Items are numbered from 1.
        public interface ICicsTsQueueService
        {
            // WRITEQ TS: appends the record and returns its item number.
            int Write(string queue, string record);
            // WRITEQ TS ITEM REWRITE: replaces an item. QIDERR or ITEMERR when it does not exist.
            void Rewrite(string queue, int item, string record);
            // READQ TS ITEM: reads one item. QIDERR or ITEMERR when it does not exist.
            CicsTsItem Read(string queue, int item);
            // READQ TS NEXT: reads the item after the last one read from the queue by any caller.
            CicsTsItem ReadNext(string queue);
            // DELETEQ TS: removes the whole queue. QIDERR when it does not exist.
            void Delete(string queue);
        }

        public sealed record CicsTsItem(string Record, int NumItems);

        // Default queue store for one instance, safe for concurrent callers.
        public class InMemoryCicsTsQueueService : ICicsTsQueueService
        {
            private const int MaxItems = 32767;
            private const int MaxLength = 32763;

            private sealed class Queue
            {
                public readonly System.Collections.Generic.List<string> Items = new();
                public int LastRead;
            }

            private readonly System.Collections.Generic.Dictionary<string, Queue> _queues = new();
            private readonly object _lock = new();

            public int Write(string queue, string record)
            {
                CheckLength(record);
                lock (_lock)
                {
                    if (!_queues.TryGetValue(Key(queue), out var q)) _queues[Key(queue)] = q = new Queue();
                    if (q.Items.Count >= MaxItems) throw new CicsConditionException("ITEMERR", CicsConditionException.Itemerr, 0);
                    q.Items.Add(record);
                    return q.Items.Count;
                }
            }

            public void Rewrite(string queue, int item, string record)
            {
                CheckLength(record);
                lock (_lock)
                {
                    var q = Existing(queue);
                    CheckItem(q, item);
                    q.Items[item - 1] = record;
                }
            }

            public CicsTsItem Read(string queue, int item)
            {
                lock (_lock) return ReadLocked(Existing(queue), item);
            }

            public CicsTsItem ReadNext(string queue)
            {
                lock (_lock)
                {
                    var q = Existing(queue);
                    return ReadLocked(q, q.LastRead + 1);
                }
            }

            public void Delete(string queue)
            {
                lock (_lock)
                {
                    if (!_queues.Remove(Key(queue))) throw new CicsConditionException("QIDERR", CicsConditionException.Qiderr, 0);
                }
            }

            private static CicsTsItem ReadLocked(Queue q, int item)
            {
                CheckItem(q, item);
                q.LastRead = item;
                return new CicsTsItem(q.Items[item - 1], q.Items.Count);
            }

            private Queue Existing(string queue) => _queues.TryGetValue(Key(queue), out var q) ? q
                : throw new CicsConditionException("QIDERR", CicsConditionException.Qiderr, 0);

            private static void CheckItem(Queue q, int item)
            {
                if (item < 1 || item > q.Items.Count) throw new CicsConditionException("ITEMERR", CicsConditionException.Itemerr, 0);
            }

            private static void CheckLength(string record)
            {
                if (string.IsNullOrEmpty(record) || record.Length > MaxLength)
                    throw new CicsConditionException("LENGERR", CicsConditionException.Lengerr, 0);
            }

            private static string Key(string queue) => (queue ?? "").TrimEnd(' ');
        }
        """;

    private const string CSharpTd = """
        // CICS transient data queues. The queue is defined in the CSD or supplied by CICS (CSMT and others).
        public interface ICicsTdQueueService
        {
            // WRITEQ TD: writes one record, the character image of the FROM area.
            void Write(string queue, string record);
        }

        // Default destination for one instance: keeps each queue's records in order, safe for concurrent callers.
        public class InMemoryCicsTdQueueService : ICicsTdQueueService
        {
            private readonly System.Collections.Generic.Dictionary<string, System.Collections.Generic.List<string>> _queues = new();
            private readonly object _lock = new();

            public void Write(string queue, string record)
            {
                lock (_lock)
                {
                    var key = (queue ?? "").TrimEnd(' ');
                    if (!_queues.TryGetValue(key, out var records)) _queues[key] = records = new();
                    records.Add(record);
                }
            }

            // The records written to a queue so far, oldest first.
            public System.Collections.Generic.IReadOnlyList<string> Records(string queue)
            {
                lock (_lock)
                    return _queues.TryGetValue((queue ?? "").TrimEnd(' '), out var records) ? records.ToArray() : System.Array.Empty<string>();
            }
        }
        """;

    private const string CSharpCounter = """
        // CICS named counters. A blank or null pool is the default pool; names ignore trailing spaces.
        // A missing counter raises INVREQ (RESP2 201) and a counter at its limit SUPPRESSED (RESP2 101).
        public interface ICicsCounterService
        {
            public const long FullwordMaximum = 0x7FFFFFFF;
            public const long DoublewordMaximum = long.MaxValue - 1;

            // DEFINE COUNTER: IBM's defaults are value 0, minimum 0 and the maximum for the counter type.
            void Define(string pool, string counter, long value, long minimum, long maximum);
            // GET COUNTER: returns the current value, then adds the increment.
            long Get(string pool, string counter, long increment = 1, bool reduce = false, bool wrap = false,
                long? compareMin = null, long? compareMax = null);
            // QUERY COUNTER: value, minimum and maximum, unchanged.
            CicsCounterValue Query(string pool, string counter);
            // UPDATE COUNTER: sets the current value.
            void Update(string pool, string counter, long value, long? compareMin = null, long? compareMax = null);
            // REWIND COUNTER: resets a counter at its limit to its minimum.
            void Rewind(string pool, string counter);
            // DELETE COUNTER
            void Delete(string pool, string counter);
        }

        public sealed record CicsCounterValue(long Value, long Minimum, long Maximum);

        // Default counter store for one instance, safe for concurrent callers.
        public class InMemoryCicsCounterService : ICicsCounterService
        {
            private sealed class Counter
            {
                public long Value;
                public long Minimum;
                public long Maximum;
            }

            private readonly System.Collections.Generic.Dictionary<string, Counter> _counters = new();
            private readonly object _lock = new();

            public void Define(string pool, string counter, long value, long minimum, long maximum)
            {
                if (minimum > maximum || minimum < 0) throw Invalid(407);
                if (value < minimum || value > maximum + 1) throw Invalid(406);
                lock (_lock)
                {
                    if (!_counters.TryAdd(Key(pool, counter), new Counter { Value = value, Minimum = minimum, Maximum = maximum }))
                        throw Invalid(202);
                }
            }

            public long Get(string pool, string counter, long increment = 1, bool reduce = false, bool wrap = false,
                long? compareMin = null, long? compareMax = null)
            {
                lock (_lock)
                {
                    var c = Existing(pool, counter);
                    if (increment < 0 || increment > c.Maximum - c.Minimum + 1) throw Invalid(406);
                    if (!InRange(c.Value, compareMin, compareMax)) throw Suppressed(103);
                    if (c.Value > c.Maximum)
                    {
                        if (!wrap) throw Suppressed(101);
                        c.Value = c.Minimum;
                    }
                    var assigned = c.Value;
                    if (increment > c.Maximum - c.Value + 1)
                    {
                        if (reduce)
                        {
                            c.Value = c.Maximum + 1;
                            return assigned;
                        }
                        if (!wrap) throw Suppressed(101);
                        assigned = c.Minimum;
                    }
                    c.Value = assigned + increment;
                    return assigned;
                }
            }

            public CicsCounterValue Query(string pool, string counter)
            {
                lock (_lock)
                {
                    var c = Existing(pool, counter);
                    return new CicsCounterValue(c.Value, c.Minimum, c.Maximum);
                }
            }

            public void Update(string pool, string counter, long value, long? compareMin = null, long? compareMax = null)
            {
                lock (_lock)
                {
                    var c = Existing(pool, counter);
                    if (!InRange(c.Value, compareMin, compareMax)) throw Suppressed(103);
                    if (value < c.Minimum || value > c.Maximum + 1) throw Invalid(406);
                    c.Value = value;
                }
            }

            public void Rewind(string pool, string counter)
            {
                lock (_lock)
                {
                    var c = Existing(pool, counter);
                    if (c.Value <= c.Maximum) throw Suppressed(102);
                    c.Value = c.Minimum;
                }
            }

            public void Delete(string pool, string counter)
            {
                lock (_lock)
                {
                    if (!_counters.Remove(Key(pool, counter))) throw Invalid(201);
                }
            }

            private Counter Existing(string pool, string counter) =>
                _counters.TryGetValue(Key(pool, counter), out var c) ? c : throw Invalid(201);

            private static bool InRange(long value, long? min, long? max) =>
                min is { } low && max is { } high && high < low
                    ? value >= low || value <= high
                    : (min is null || value >= min) && (max is null || value <= max);

            private static string Key(string pool, string counter) => (pool ?? "").Trim() + "\0" + (counter ?? "").TrimEnd(' ');

            private static CicsConditionException Invalid(int resp2) => new("INVREQ", CicsConditionException.Invreq, resp2);

            private static CicsConditionException Suppressed(int resp2) => new("SUPPRESSED", CicsConditionException.Suppressed, resp2);
        }
        """;
}

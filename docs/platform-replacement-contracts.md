# Explicit platform replacement contracts

**Last updated**: 2026-12-01

An application can replace a platform service without redistributing its SDK
copybooks. That choice must be explicit, preserve the application's uses, and
remain distinct from recovering the original platform implementation.

## Terminal input events

`contracts/cics-terminal-events-v1.json` declares a bounded
DFHAID modernization recipe: EIBAID comparisons against DFHENTER, DFHCLEAR,
DFHPA1–3 and DFHPF1–24 become comparisons against named target input events.
It supplies no IBM byte values, binary layout or banking-action mapping.
The IBM CICS documentation index is a general platform reference, not evidence
that a particular application's behavior or target adapter has been verified.

Doctor uses `contracts/cics-terminal-and-bms-v1.json` (DFHAID screen keys and
DFHBMSCA attributes) by default, so every estate gets the same IBM platform
knowledge without a setting. `REKT_PLATFORM_CONTRACTS` only overrides it: point it
at another contract (an absolute path on the host), or set it to `none` to
switch platform contracts off:

```bash
export REKT_PLATFORM_CONTRACTS="$PWD/contracts/cics-terminal-events-v1.json"
./doctor.sh rekt-full
```

The setting can alternatively be placed in `Config/ai-config.local.env` using
its absolute path. Existing licensed, supplied DFHAID definitions take
precedence.

Preprocessing creates a marked, analysis-only declaration projection without
VALUE clauses. Its profile, bytes, staging provenance and native syntax are
bound by hashes. The export records `PLATFORM_COPY`, not a resolved vendor
`COPY` or callable COBOL program. The strict gate independently checks the
profile, projection, predicates and original source uses. Business COPY
definitions and all existing coverage checks remain mandatory.

Supported predicates include equality, negation, and abbreviated alternatives
such as `EIBAID = DFHPA1 OR DFHPA2 OR DFHPA3`. Every supported native predicate
is retained as a target implementation requirement. Aggregate `DFHAID` uses,
byte/layout access, writes, arithmetic, symbol-to-symbol comparisons and
unsupported mixed conditions remain explicit blockers. In particular,
`EIBAID = DFHAID` is **not** interpreted as ENTER, null or another key.

The conversion context excludes the projection's group from ordinary data
storage and requires named-event implementations that preserve the original
branches. A key must not be assigned directly to an invented business action.
Compile the generated project and test its event routing separately; accepted
dependency evidence is not runtime or behavioral-equivalence verification.

## BMS output attributes

With native patch 0029, `contracts/cics-terminal-and-bms-v1.json`
adds an independently checked DFHBMSCA recipe. Select that profile explicitly
instead of the event-only profile to enable both recipes. Supplied genuine
copybooks still take precedence over projections; historical generated files
without accepted provenance do not.

The bounded attribute recipe covers DFHBMASK (autoskip), DFHBMPRF (protected
and MDT set), DFHBMFSE (MDT set), DFHNEUTR (neutral colour), DFHGREEN (green)
and DFHUNDLN (underscore). It supplies symbolic meanings, not IBM byte values.
Every supported scalar MOVE must bind a unique declared output subfield to
its actual map, mapset, named field and hash-bound BMS layout. Attribute,
colour and highlighting symbols must target the appropriate A/C/H subfield.
Ambiguous fields, incompatible suffixes, arithmetic, writes to constants and
unsupported assignments remain blockers.

Character literal `'A'` assignments to A subfields and HIGH-VALUE(S)
assignments to C/H subfields are retained as distinct original source
assignments, not converted to guessed bytes or interpreted as named flags.
The target adapter must implement their original CICS/character-encoding
semantics and behavior-test the edit/protect transitions. Accepted dependency
bindings do not certify a working screen or equivalent target behavior.

## CICS-supplied TD queues

CICS supplies some transient data queues in group DFHDCTG, so an estate's CSD
never defines them. `contracts/ibm-platform-services-v1.json` lists them under
`cicsSuppliedTdQueues`: CESE, CESO, CSML, CSMT and CSSL, each with IBM's
[required TD queue definitions](https://www.ibm.com/docs/en/cics-ts/6.x?topic=resources-required-tdqueue-definitions)
page. A `WRITEQ TD` to one of these queues binds to the profile entry, hashed
like a runtime contract, when the CSD does not define the queue. A CSD
definition of the same name still wins. The estate profiles in
`contracts/estates/` carry the same entries because they replace the built-in
profile.

The target writes each record to its own log or destination through the
generated `ICicsTdQueueService` (see [Generated CICS runtime](#generated-cics-runtime)).
The site chooses the queue type, so no record length or data set is implied.
CSSN is not listed because IBM does not document it in DFHDCTG.

## CICS temporary storage queues

`WRITEQ TS`, `READQ TS` and `DELETEQ TS` (TS is the default when neither TS nor
TD is written) export as `CICS_TSQUEUE` bindings with
`definitionScope: cics-dynamic-storage`. CICS creates a TS queue on its first
write, so no CSD definition is needed or looked up. The queue name is either a
literal (`QUEUE` up to 8 characters, `QNAME` up to 16) or a data item the
program fills at run time; the latter is recorded as
`targetResolution: {kind: runtime-data-item, operand}` and the data item is
bound like any other CICS data operand.

The converted code must use the generated `ICicsTsQueueService` (see
[Generated CICS runtime](#generated-cics-runtime)), which has this interface:

- `write(queue, record)` appends a record and returns its item number;
  `rewrite(queue, item, record)` replaces one (WRITEQ with ITEM and REWRITE).
- `read(queue, item)` and `readNext(queue)` return a record and the item count
  (NUMITEMS); the read-next position belongs to the queue, not to the task.
- `delete(queue)` removes the whole queue.
- A missing queue raises QIDERR and a missing item ITEMERR, which the program
  can test with `DFHRESP(QIDERR)` or `DFHRESP(ITEMERR)`. An empty record or one
  longer than 32763 raises LENGERR, and a 32768th item ITEMERR.
- MAIN, AUXILIARY and NOSUSPEND are storage hints and do not change results.

SYSID, POOL and other options, and `READQ TD`/`DELETEQ TD`, are still refused.

## CICS named counters

`DEFINE`, `GET`, `QUERY`, `UPDATE`, `REWIND` and `DELETE` with `COUNTER` or
`DCOUNTER` export as `CICS_COUNTER` bindings with
`definitionScope: cics-named-counter-server`. A named counter lives in a
coupling facility pool and is created by `DEFINE COUNTER`, so no CSD
definition is needed or looked up. The counter and pool names are a literal,
a read-only constant, or a data item filled at run time
(`targetResolution: {kind: runtime-data-item}`). Without `POOL` the binding
says `pool: {selection: default}`: the site's DFHNCOPT table or the NCPLDFT
system parameter picks the pool.

Only the options IBM documents for each verb are accepted (`VALUE`,
`MINIMUM`, `MAXIMUM`, `INCREMENT`, `REDUCE`, `WRAP`, `COMPAREMIN`,
`COMPAREMAX`, `NOSUSPEND`, `RESP`, `RESP2`, `NOHANDLE`). `GET` and `UPDATE`
need `VALUE`, and `DEFINE` with `MINIMUM` needs `VALUE`.

The converted code must use the generated `ICicsCounterService` (see
[Generated CICS runtime](#generated-cics-runtime)), which has this interface:

- `define(pool, counter, value, minimum, maximum)` creates a counter;
  `delete(pool, counter)` removes it.
- `get(pool, counter, increment, reduce, wrap)` returns the current value and
  then adds the increment; `query` returns value, minimum and maximum without
  changing them.
- `update(pool, counter, value)` and `rewind(pool, counter)` set the value.
- Values are 4 bytes for `COUNTER` and 8 bytes for `DCOUNTER`. A counter at
  its limit raises SUPPRESSED (RESP2 101) unless `WRAP` or `REDUCE` is given,
  a value outside `COMPAREMIN`/`COMPAREMAX` SUPPRESSED (RESP2 103), and a
  missing counter INVREQ (RESP2 201), as in IBM's
  [GET COUNTER](https://www.ibm.com/docs/en/cics-ts/6.x?topic=summary-get-counter-dcounter)
  reference.

## Generated CICS runtime

When converted code refers to one of the services above, the build
scaffolding writes it into the shared namespace, next to the call-target
interfaces, in Java and C#:

| Commands | Interface | Default |
|----------|-----------|---------|
| `WRITEQ`/`READQ`/`DELETEQ TS` | `ICicsTsQueueService` (`CicsTsItem`) | `InMemoryCicsTsQueueService` |
| `WRITEQ TD` | `ICicsTdQueueService` | `InMemoryCicsTdQueueService` |
| `DEFINE`/`GET`/`QUERY`/`UPDATE`/`REWIND`/`DELETE COUNTER` | `ICicsCounterService` (`CicsCounterValue`) | `InMemoryCicsCounterService` |

Conditions are thrown as `CicsConditionException` with the CICS `RESP` and
`RESP2` values, so a `RESP` option stores the code and its absence lets the
condition propagate. The converter prompt names these types for each program
whose evidence binds a TS queue, TD queue or counter, and tells the model not
to declare its own or to use Redis, a broker or another client library. A copy
the model declares anyway is removed before the build.

The defaults are thread-safe and keep data in memory, so they are correct for
one running instance only. The Java ones are `@Singleton` CDI beans. Running
more than one instance, or keeping data across a restart, needs a shared store
(a database table, Redis or similar) behind the same interface: register it as
the preferred bean (`@Alternative @Priority` in Quarkus, `@Primary` in Spring,
or the DI registration in .NET). The converted programs do not change.

## Terminal RECEIVE without a map and HANDLE AID

`RECEIVE` without `MAP` reads the terminal input into a data item. It takes
`INTO` or `SET`, `LENGTH` or `FLENGTH` (required with `INTO`/`SET`),
`MAXLENGTH` or `MAXFLENGTH`, `NOTRUNCATE` and the `RESP` options. The data
items are bound like other CICS data operands.

`HANDLE AID` names up to 16 attention keys (ENTER, CLEAR, CLRPARTN, PA1-PA3,
PF1-PF24, ANYKEY, OPERID, LIGHTPEN, TRIGGER), each with an optional
paragraph label bound as `CICS_LABEL`; a key without a label is ignored. The
target dispatches on the key the user pressed, as in
[terminal input events](#terminal-input-events).

## Containers on the current channel

`GET CONTAINER` and `PUT CONTAINER` without `CHANNEL` use the channel the
program was started or linked with. They bind like the `CHANNEL` form; the
target passes the current channel to the container service. BTS options
(`ACTIVITY`, `ACQACTIVITY`, `PROCESS`, `ACQPROCESS`) are refused.

## Generic file keys

`READ`, `STARTBR` and `DELETE` on a file may use `GENERIC` when they also give
`KEYLENGTH` and `RIDFLD`. The target matches records whose key starts with the
first `KEYLENGTH` bytes of `RIDFLD`. `GENERIC` on any other command, or
without `KEYLENGTH`, is refused.

## Interval START

`START TRANSID` with `INTERVAL`, `TIME`, or `AFTER`/`AT` with `HOURS`,
`MINUTES` and `SECONDS` binds the transaction like `RETURN TRANSID`, with
`controlEffect: interval-start`, and adds a `CICS_RUN` dependency on its
program. The transaction must be defined in the CSD. The target schedules the
transaction after the interval (now when none is given), with no data passed.
`FROM`, `LENGTH`, `TERMID`, `USERID`, `SYSID`, `REQID`, `QUEUE`, `CHANNEL`
and the other options are refused.

## Platform operations without a contract (assisted mode)

A valid IBM CICS command or option that no contract covers yet, an MQ call, a file, queue or
transaction missing from the CSD, and a dynamic CALL whose target is unknown do not block a
program in the default assisted mode. They are assumptions, and they go through the same
scaffold as call-target interfaces (`I<Callee>Service`): one generated interface per program,
`I<Program>PlatformBoundary`, with one method per distinct operation.

```java
public interface ILgwebst5PlatformBoundary {
    // ASSUMPTION: behaviour unknown: Exec Cics Start Transid('SSST') After Minutes(1) Resp(WS-RESP) . (genapp/cbl/lgwebst5.cbl:761)
    int cicsStartSsst(Object... operands);
}
```

C# uses `int CicsStartSsst(params object[] operands)`. The return value is a CICS-style response
code (0 = NORMAL). The prompt tells the AI to call the method with the operation's operands, to
mark the call with `// ASSUMPTION:` and not to invent what it does. Implement the interface when
the behaviour is known, or add a contract or CSD definition and re-parse; the program then plans as
Verified and is listed under **Needs re-conversion**. An EXEC CICS command or option IBM does not
define is still a hard block. See [dependency eligibility](dependency-health-and-flow-explorer.md#dependency-eligibility-assisted-strict-and-draft).

## Unresolved application AID semantics

`UNRESOLVED_CICS_AID_SEMANTIC` identifies a condition involving standalone
DFHAID rather than a supported named key. It is not a profile hash failure.
Preserve the condition and keep the conversion gate closed unless application
or genuine SDK evidence establishes its semantics. In particular, do not
silently remove the term from `EIBAID = DFHAID OR DFHPF12`, or map it to ENTER,
CLEAR or PF12. For Bank-of-Z, the IBM `DFHAID` group layout shows that the
term can never be true. The documented correction is recorded in
[bank-of-z-source-corrections.md](bank-of-z-source-corrections.md).

A named-key equality joined with `AND` to complete application relations,
such as `EIBAID = DFHENTER AND COMM-UPD = 'Y'`, is supported. The event
equality is recorded as an `application-and-conjunct` usage. The application
relation stays in the original source and is not interpreted. OR mixing,
abbreviated objects, negated event operands and bare application operands
remain blockers.

Neither recipe replaces missing business source or approves general CICS/Db2
conversion.

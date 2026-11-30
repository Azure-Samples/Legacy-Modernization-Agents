# Explicit platform replacement contracts

**Last updated**: 2026-11-30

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

The target writes each record to its own log or destination. The site chooses
the queue type, so no record length or data set is implied. CSSN is not listed
because IBM does not document it in DFHDCTG.

## CICS temporary storage queues

`WRITEQ TS`, `READQ TS` and `DELETEQ TS` (TS is the default when neither TS nor
TD is written) export as `CICS_TSQUEUE` bindings with
`definitionScope: cics-dynamic-storage`. CICS creates a TS queue on its first
write, so no CSD definition is needed or looked up. The queue name is either a
literal (`QUEUE` up to 8 characters, `QNAME` up to 16) or a data item the
program fills at run time; the latter is recorded as
`targetResolution: {kind: runtime-data-item, operand}` and the data item is
bound like any other CICS data operand.

The converted code must use a target scratch-queue service with this
interface:

- `write(queue, record)` appends a record and returns its item number;
  `rewrite(queue, item, record)` replaces one (WRITEQ with ITEM and REWRITE).
- `read(queue, item)` and `readNext(queue)` return a record and the item count
  (NUMITEMS); the read-next position belongs to the queue, not to the task.
- `delete(queue)` removes the whole queue.
- A missing queue raises QIDERR and a missing item ITEMERR, which the program
  can test with `DFHRESP(QIDERR)` or `DFHRESP(ITEMERR)`.
- MAIN, AUXILIARY and NOSUSPEND are storage hints and do not change results.

SYSID, POOL and other options, and `READQ TD`/`DELETEQ TD`, are still refused.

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

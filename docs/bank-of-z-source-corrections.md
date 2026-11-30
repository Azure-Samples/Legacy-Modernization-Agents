# Bank-of-Z source corrections

**Last updated**: 2026-11-30

[IBM Bank-of-Z](https://github.com/IBM/Bank-of-Z) is a public demonstration estate. Its source is never committed to this repository; copy it into `source/bank-of-z/` as the [demo guide](demo-guide.md#ibm-bank-of-z) describes. Two places in the upstream source are wrong on CICS too, and Starforge correctly reports the affected programs as **Partial**. This page records the evidence and the corrections; [Apply the corrections to a fresh copy](#apply-the-corrections-to-a-fresh-copy) gives the commands.

## PF12 termination: `EIBAID = DFHAID OR DFHPF12`

Programs: BNK1CAC, BNK1CCA, BNK1CRA, BNK1DCS, BNK1TFN and BNK1UAC. The line is
identical in upstream `IBM/Bank-of-Z` (`src/base/cics/cobol`), so it is not a
local transcription error.

**Evidence**

- `EIBAID` is a one-byte field (`PIC X`).
- In the IBM CICS `DFHAID` copybook, `DFHAID` is the `01` group containing
  the AID constants. It starts with `DFHNULL` (space), followed by `DFHENTER`
  (quote), `DFHCLEAR` (underscore), the PA keys and the PF keys. It is not an
  individual key.
- The abbreviated condition expands to
  `EIBAID = DFHAID OR EIBAID = DFHPF12`.
- COBOL compares a one-byte item with a group alphanumerically. The shorter
  operand is padded with spaces. Byte 2 of the padded `EIBAID` is a space.
  Byte 2 of the group is the `DFHENTER` quote. So `EIBAID = DFHAID` is false
  for every `EIBAID` value.
- In every occurrence, the branch calls `SEND-TERMINATION-MSG` and ends with
  `EXEC CICS RETURN`. The other AID keys have their own `WHEN` branches.

**Correction**

The condition is now `EIBAID = DFHPF12`. Runtime behaviour on CICS does not
change: PF12 was already the only key that could reach this branch. The
comment "If the aid or Pf12 is pressed" was updated to match.

The parser still reports `UNRESOLVED_CICS_AID_SEMANTIC` for any remaining
standalone `DFHAID` comparison. Regression coverage is in
`CobolToQuarkusMigration.Tests/Samples/BankOfZSourceCorrectionTests.cs`.

## CLEAR key in BNK1CCS: `SEND MAP('BNK1CCM')`

Program: BNK1CCS, the `WHEN EIBAID = DFHCLEAR` branch.

**Evidence**

- `bms/BNK1CCM.bms` defines mapset `BNK1CCM` (`DFHMSD`) with one map, `BNK1CC` (`DFHMDI`). There is no map named `BNK1CCM`.
- Without `MAPSET`, CICS uses the `MAP` name as the mapset name, so the command asks for map `BNK1CCM` in mapset `BNK1CCM`, which does not exist.
- The program's other `SEND MAP` commands use `MAP('BNK1CC') MAPSET('BNK1CCM')`.

**Correction**

`EXEC CICS SEND MAP('BNK1CC') MAPSET('BNK1CCM') MAPONLY ERASE FREEKB END-EXEC`, the same map the rest of the program sends.

## Mixed ENTER conditions in BNK1DCS

`IF EIBAID = DFHENTER AND COMM-UPD NOT = 'Y'` and
`IF EIBAID = DFHENTER AND COMM-UPD = 'Y'` are valid source and were not
changed. Starforge binds the `EIBAID = DFHENTER` conjunct while
leaving the application relation in the original source.

## CICS PROGRAM `DYNAMIC` default (parser, not source)

`source/bank-of-z/cics/bank-of-z-definitions.yaml` omits `dynamic` for `UPDCUST`, `GETCOMPY` and `GETSCODE`. IBM CICS defines the PROGRAM resource attribute `DYNAMIC({NO|YES})` with default `NO`, so the YAML is intentionally left unchanged and Starforge applies that default, recording `dynamicProvenance: cics-default` on the binding. Explicit `YES`, invalid values and missing PROGRAM definitions remain blocking.

## CEEIGZCT is not part of Bank-of-Z

CRECUST copies `CEEIGZCT`, the Language Environment condition-token copybook. It is IBM licensed material shipped with z/OS Language Environment (sample library `SCEESAMP`), not part of the Bank-of-Z repository, so this project cannot ship it. Without it CRECUST, and BNK1CCS which links to CRECUST, stay **Partial**. If you have z/OS, copy the member into `source/bank-of-z/copy/CEEIGZCT.cpy`; it never goes into git (`*.cpy` is ignored outside the shipped samples).

## Apply the corrections to a fresh copy

Run from the repository root after copying Bank-of-Z into `source/bank-of-z/`:

```bash
cd source/bank-of-z
sed -i.bak 's/EIBAID = DFHAID OR DFHPF12/EIBAID = DFHPF12/' cobol/*.cbl
perl -0pi.bak -e "s/SEND MAP\('BNK1CCM'\)\n/SEND MAP('BNK1CC')\n                           MAPSET('BNK1CCM')\n/" cobol/BNK1CCS.cbl
rm cobol/*.bak
cd ../..
./doctor.sh rekt-full
```

Checked on 2026-11-30 against upstream `418a6c0`:

| Copy | Full | Partial |
|---|---|---|
| Upstream as is | 24 of 32 | 8: the six PF12 programs, BNK1CCS and CRECUST |
| With both corrections | 30 of 32 | CRECUST and BNK1CCS (CEEIGZCT) |
| With both corrections and CEEIGZCT | 32 of 32 | none |

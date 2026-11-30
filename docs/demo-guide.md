# Demo guide

**Last updated**: 2026-11-30

Three estates to show Project Starforge with, smallest first. Only the first ships with this repository. The other two are public samples you copy from their own repositories; their source is never committed here (`source/` is git-ignored, and so are COBOL, copybook and JCL files anywhere outside `samples/quickstart/`).

| Estate | Size | What it shows | Where it comes from |
|---|---|---|---|
| [Quickstart](#quickstart-5-minutes) | 2 programs, 4 copybooks, 1 job | Batch file processing, a CALLed subprogram, packed decimal, JCL step conditions | `samples/quickstart/` (MIT, part of this repository) |
| [IBM Bank-of-Z](#ibm-bank-of-z) | 32 programs | CICS online banking: BMS screens, COMMAREAs, Db2, VSAM | [github.com/IBM/Bank-of-Z](https://github.com/IBM/Bank-of-Z) |
| [AWS CardDemo](#aws-carddemo) | 44 programs | CICS card management plus batch, Db2, IMS and MQ variants | [github.com/aws-samples/aws-mainframe-modernization-carddemo](https://github.com/aws-samples/aws-mainframe-modernization-carddemo) |

Run `./doctor.sh setup` once before any of them (see [Quick Start](../README.md#quick-start)). `rekt-full` needs Docker for Neo4j but calls no model; conversion needs your AI endpoint.

## Quickstart (5 minutes)

```bash
cp -R samples/quickstart source/quickstart
./doctor.sh rekt-full
./doctor.sh portal                  # http://localhost:5028
./doctor.sh convert-only --language java --java-framework spring --source source/quickstart
```

What to expect:

- `rekt-full` reports **✅ Full** for `ORDBATCH` and `ORDVALID`, no missing copybooks, nothing to teach, and one JCL job (`ORDJOB`).
- **Estate Mission Control** in the portal shows the job, its two steps, the `ORDBATCH → ORDVALID` call and the copybooks.
- The **🔁 AI Loop** tab follows the conversion: each model call, the compile gate and parity check. **📊 Token usage** shows what it cost.
- `samples/quickstart/testdata/` holds eight sample orders and the report the original COBOL writes for them, so the converted program can be checked against the original. See [samples/quickstart/README.md](../samples/quickstart/README.md).

## IBM Bank-of-Z

Copy only the base CICS application, its CICS resource definitions and the batch JCL. Do not copy `src/api/`: its z/OS Connect provider files carry a second `XFRFUN.cpy`, and two copybooks with one name make the parse ambiguous.

```bash
git clone --depth 1 https://github.com/IBM/Bank-of-Z /tmp/Bank-of-Z
mkdir -p source/bank-of-z/cics
cp -R /tmp/Bank-of-Z/src/base/cics/{cobol,copy,bms} source/bank-of-z/
cp -R /tmp/Bank-of-Z/src/base/batch/jcl source/bank-of-z/
cp /tmp/Bank-of-Z/.setup/zconfig/bank-of-z-definitions.yaml source/bank-of-z/cics/
./doctor.sh rekt-full
```

As published, 24 of the 32 programs read **Full**. The rest are **Partial** for real reasons, which makes them good demo material:

- Six programs test `EIBAID = DFHAID OR DFHPF12`. `DFHAID` is the whole AID group, so that half of the condition is never true.
- BNK1CCS sends a map name that does not exist in its mapset.
- CRECUST copies `CEEIGZCT`, an IBM Language Environment copybook that is not part of Bank-of-Z and cannot be shipped here.

[Bank-of-Z source corrections](bank-of-z-source-corrections.md) has the evidence and two commands that fix the first two; after them 30 of 32 read Full, and the last two only need `CEEIGZCT` from a z/OS system.

Good things to show: the CICS transaction and screen map in Estate Mission Control, a **✂️ Carve-out plan** slice around `INQCUST`, and `./doctor.sh convert-only --language java --java-framework spring --program INQCUST.cbl --include-callees`.

## AWS CardDemo

Copy the whole `app/` folder. Each subfolder (`cbl`, `cpy`, `bms`, `jcl`, `csd` and the Db2, IMS and MQ variants) is picked up automatically, and the CICS CSD files, Db2 DCLGEN members, Db2 `CREATE TABLE` DDL and IDCAMS VSAM definitions are found without settings.

```bash
git clone --depth 1 https://github.com/aws-samples/aws-mainframe-modernization-carddemo /tmp/carddemo
mkdir -p source/carddemo
cp -R /tmp/carddemo/app/. source/carddemo/
./doctor.sh rekt-full --parallel 4
```

As published (checked on 2026-11-30 against upstream `59cc6c2`), 36 of the 44 programs read **Full**. The other 8 are **Partial** for these reasons:

- The three MQ programs (`COPAUA0C`, `COACCT01`, `CODATE01`) copy the IBM MQ copybooks (`CMQV`, `CMQMDV` and others), which are IBM licensed and not part of CardDemo. They stay **Partial** unless you add them from an MQ installation.
- Five online programs (`COCRDLIC`, `COACTVWC`, `COCRDSLC`, `COCRDUPC` and `COTRTLIC` in the Db2 variant) move a field attribute (`DFHBMDAR`) into a colour field of the output map (`...C OF ...O`) instead of the attribute field of the input map (`...A OF ...I`). `COCRDLIC` also has a stray `I` on its own line (line 790 of the current upstream file). These are source bugs; Starforge reports them and does not guess around them, so the programs stay **Partial** until the lines are corrected.

Good things to show: the batch jobs and their VSAM files in Estate Mission Control (`./doctor.sh jcl` from the terminal), the online sign-on flow (`COSGN00C` hands over to `COMEN01C` or `COADM01C`), and converting one batch job with `./doctor.sh run --job <JOB> --language CSharp`.

## Several estates at once

Each top-level folder of `source/` is its own estate, so all three can sit side by side. `rekt-full` prints one `Found:` line per estate and **Estate Mission Control** has an estate filter. Use `--source source/<estate>` on `convert-only` to convert one of them.

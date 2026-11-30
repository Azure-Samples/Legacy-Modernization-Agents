# Quickstart demo estate

A small COBOL batch estate written for Project Starforge and shipped under the repository's MIT licence. It is not taken from any customer or third-party code. Use it to try the whole flow in a few minutes before you copy your own estate into `source/`.

| File | What it is |
|---|---|
| `cbl/ORDBATCH.cbl` | Batch main program. Reads the day's orders, CALLs `ORDVALID` for each one, prices the accepted orders in packed decimal (`COMP-3`) and writes a report with batch totals. Ends with return code 4 when any order was rejected |
| `cbl/ORDVALID.cbl` | Called subprogram. Checks one order with `EVALUATE` and 88-level conditions and returns accepted or a rejection reason |
| `cpy/ORDREC.cpy` | 80-byte order record |
| `cpy/VALRES.cpy` | Validation result passed back by `ORDVALID` |
| `cpy/ORDTOT.cpy` | Batch totals (`COMP-3`) |
| `cpy/ORDRPT.cpy` | 80-byte report lines |
| `jcl/ORDJOB.jcl` | `STEP010` runs `ORDBATCH`; `STEP020` prints the report with `IEBGENER` unless `STEP010` ended above 4 |
| `testdata/ORDERS.dat` | Eight orders, one 80-byte record per line. Each rejection reason occurs once |
| `testdata/EXPECTED-REPORT.txt` | The report the original COBOL writes for `ORDERS.dat` |

Pricing: quantity × unit price, plus 12.50 for express orders, less the order's discount percentage. Returns are negated. The expected totals are 4 accepted, net 1,394.05, discount 102.06.

## Run the demo

From the repository root, after `./doctor.sh setup`:

```bash
cp -R samples/quickstart source/quickstart
./doctor.sh rekt-full          # parse and load the graph; no model call
./doctor.sh portal             # http://localhost:5028
./doctor.sh convert-only --language java --java-framework spring --source source/quickstart
```

`rekt-full` should report both programs as **✅ Full** with nothing missing and nothing to teach, and one JCL job. In the portal, **Estate Mission Control** shows the job, the `ORDBATCH → ORDVALID` call and the copybooks; the **🔁 AI Loop** tab follows the conversion. Use `--language CSharp` for C#.

## Check the original behaviour (optional)

With [GnuCOBOL](https://gnucobol.sourceforge.io/) installed you can run the COBOL itself and compare the report with the expected one. The programs read fixed 80-byte records without line ends, so the line ends in `ORDERS.dat` are removed first and the report is folded back into lines:

```bash
cd samples/quickstart
cobc -x -I cpy -o /tmp/ordbatch cbl/ORDBATCH.cbl cbl/ORDVALID.cbl
tr -d '\n' < testdata/ORDERS.dat > /tmp/orders.dat
ORDERS=/tmp/orders.dat ORDRPT=/tmp/ordrpt.dat /tmp/ordbatch; echo "RC=$?"   # RC=4
diff <(fold -w 80 /tmp/ordrpt.dat; echo) testdata/EXPECTED-REPORT.txt && echo "report matches"
```

The same input and expected report can be used to check the converted Java or C#.

For larger public estates (IBM Bank-of-Z, AWS CardDemo), see the [demo guide](../../docs/demo-guide.md).

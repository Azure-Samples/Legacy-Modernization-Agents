# Bundled system copybooks

**Last updated**: 2026-12-02

`tools/system-copybooks/` supplies reference Db2 SQL copybook definitions when
no accepted definition of the same name exists in the source tree. Supplied
definitions always take precedence. Unverified generated candidates and
placeholders do not suppress a bundled definition. Original business sources and
rejected candidates are not modified. The preprocessing and staging provenance
chain records the selected file and verifies its SHA-256 digest; strict and
assisted dependency evidence remain required.

## SQLCA and SQLDA

`tools/system-copybooks/SQLCA.cpy` and `tools/system-copybooks/SQLDA.cpy` are
clean-room reference definitions authored for this repository under its root
[MIT License](../LICENSE) from IBM's public Db2 for z/OS documentation:

- `SQLCA`: <https://www.ibm.com/docs/en/db2-for-zos/13.0.0?topic=programs-sqlca>
- `SQLDA`: <https://www.ibm.com/docs/en/db2-for-zos/13.0.0?topic=sqlda-included>

Staging explicit files lets Starforge expand `EXEC SQL INCLUDE SQLCA` and
`EXEC SQL INCLUDE SQLDA` (or `COPY SQLCA` / `COPY SQLDA`) and hash-bind the same
definition used during analysis. These are declared reference definitions for
the standard Db2 SQL precompiler interface, not an assertion that they match a
customer's site-modified copybooks, compiler ABI or encoding. For an assessment
of a production estate that customizes them, supply the estate's actual SDK
copybooks in `source/`.

## Bank-of-Z platform inputs

Bank-of-Z is a demo application, not a self-contained replacement for z/OS
middleware. Its build configuration adds `SDFHCOB` to the COBOL `SYSLIB` search
path for CICS programs:
<https://github.com/IBM/Bank-of-Z/blob/main/.setup/build/languages/Cobol.yaml>.
Its [prerequisites](https://ibm.github.io/Bank-of-Z/docs/installation-and-setup/prerequisites)
include CICS and Db2.

The local upstream test checkout contains DFHAID and DFHBMSCA files bearing IBM
restricted-material notices. They are not bundled or copied into this project.
Obtain appropriately licensed, version-matching CICS definitions before using
them as conversion evidence. The incomplete files under `copy-generated/` are
not approved substitutes, and demo status does not waive these requirements.

For modernization that replaces terminal input with named target events, an
[explicit platform-replacement contract](platform-replacement-contracts.md)
can account for supported DFHAID comparisons without supplying vendor bytes.
This does not resolve aggregate/layout uses or DFHBMSCA.

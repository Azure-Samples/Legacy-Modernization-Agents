      *----------------------------------------------------------------
      * SQLDA - Db2 SQL Descriptor Area (COBOL reference layout).
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * Written from public IBM Db2 for z/OS SQL documentation so
      * Starforge can resolve EXEC SQL INCLUDE SQLDA when the estate
      * does not supply its own SQLDA copybook:
      * https://www.ibm.com/docs/en/db2-for-zos/13.0.0?topic=sqlda-included
      *----------------------------------------------------------------
       01  SQLDA.
           05  SQLDAID                 PIC X(8).
           05  SQLDABC                 PIC S9(9) COMP-5.
           05  SQLN                    PIC S9(4) COMP-5.
           05  SQLD                    PIC S9(4) COMP-5.
           05  SQLVAR                  OCCURS 0 TO 750 TIMES
                                       DEPENDING ON SQLN.
               10  SQLVAR1.
                   15  SQLTYPE         PIC S9(4) COMP-5.
                   15  SQLLEN          PIC S9(4) COMP-5.
                   15  SQLPRCSN-SCALE  REDEFINES SQLLEN.
                       20  SQLPRECISION PIC X(1).
                       20  SQLSCALE    PIC X(1).
                   15  SQLDATA         POINTER.
                   15  SQLIND          POINTER.
                   15  SQLNAME.
                       49  SQLNAMEL    PIC S9(4) COMP-5.
                       49  SQLNAMEC    PIC X(30).
               10  SQLVAR2             REDEFINES SQLVAR1.
                   15  SQLVAR2-RESERVED-1 PIC S9(9) COMP-5.
                   15  SQLLONGLEN      REDEFINES SQLVAR2-RESERVED-1
                                       PIC S9(9) COMP-5.
                   15  SQLVAR2-RESERVED-2 PIC S9(9) COMP-5.
                   15  SQLDATALEN      POINTER.
                   15  SQLDATATYPE-NAME.
                       20  SQLDATATYPE-NAMEL PIC S9(4) COMP-5.
                       20  SQLDATATYPE-NAMEC PIC X(30).

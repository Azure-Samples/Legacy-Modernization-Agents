      *----------------------------------------------------------------
      * SQLCA - Db2 SQL Communication Area (COBOL reference layout).
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * Written from public IBM Db2 for z/OS SQL documentation so
      * Starforge can resolve EXEC SQL INCLUDE SQLCA when the estate
      * does not supply its own SQLCA copybook:
      * https://www.ibm.com/docs/en/db2-for-zos/13.0.0?topic=programs-sqlca
      *----------------------------------------------------------------
       01  SQLCA.
           05  SQLCAID         PIC  X(8).
           05  SQLCABC         PIC  S9(9) COMP-5.
           05  SQLCODE         PIC  S9(9) COMP-5.
           05  SQLERRM.
               49  SQLERRML    PIC  S9(4) COMP-5.
               49  SQLERRMC    PIC  X(70).
           05  SQLERRP         PIC  X(8).
           05  SQLERRD         OCCURS 6 TIMES
                               PIC  S9(9) COMP-5.
           05  SQLWARN.
               10  SQLWARN0    PIC  X(1).
               10  SQLWARN1    PIC  X(1).
               10  SQLWARN2    PIC  X(1).
               10  SQLWARN3    PIC  X(1).
               10  SQLWARN4    PIC  X(1).
               10  SQLWARN5    PIC  X(1).
               10  SQLWARN6    PIC  X(1).
               10  SQLWARN7    PIC  X(1).
               10  SQLWARN8    PIC  X(1).
               10  SQLWARN9    PIC  X(1).
               10  SQLWARNA    PIC  X(1).
           05  SQLSTATE        PIC  X(5).

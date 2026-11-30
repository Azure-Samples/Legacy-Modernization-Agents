      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * ORDTOT: batch counters and amounts, packed decimal.
      *----------------------------------------------------------------
       01  ORDER-TOTALS.
           05  TOT-READ            PIC S9(7)     COMP-3 VALUE 0.
           05  TOT-ACCEPTED        PIC S9(7)     COMP-3 VALUE 0.
           05  TOT-REJECTED        PIC S9(7)     COMP-3 VALUE 0.
           05  TOT-GROSS           PIC S9(11)V99 COMP-3 VALUE 0.
           05  TOT-DISCOUNT        PIC S9(11)V99 COMP-3 VALUE 0.
           05  TOT-NET             PIC S9(11)V99 COMP-3 VALUE 0.

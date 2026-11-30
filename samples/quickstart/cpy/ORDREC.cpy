      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * ORDREC: one order from the ORDERS file (80 bytes).
      *----------------------------------------------------------------
       01  ORDER-RECORD.
           05  ORD-ID              PIC X(8).
           05  ORD-CUSTOMER        PIC X(6).
           05  ORD-TYPE            PIC X.
               88  ORD-STANDARD        VALUE 'S'.
               88  ORD-EXPRESS         VALUE 'E'.
               88  ORD-RETURN          VALUE 'R'.
           05  ORD-QTY             PIC 9(5).
           05  ORD-UNIT-PRICE      PIC 9(5)V99.
           05  ORD-DISCOUNT-PCT    PIC 99.
           05  FILLER              PIC X(51).

      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * VALRES: answer from ORDVALID for one order.
      *----------------------------------------------------------------
       01  VALIDATION-RESULT.
           05  VAL-ANSWER          PIC X.
               88  VAL-OK              VALUE 'Y'.
               88  VAL-REJECTED        VALUE 'N'.
           05  VAL-REASON-CODE     PIC 99.
               88  VAL-NO-REASON       VALUE 0.
               88  VAL-BAD-QTY         VALUE 10.
               88  VAL-BAD-PRICE       VALUE 20.
               88  VAL-BAD-TYPE        VALUE 30.
               88  VAL-BAD-DISCOUNT    VALUE 40.
           05  VAL-REASON-TEXT     PIC X(30).

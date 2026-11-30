       IDENTIFICATION DIVISION.
       PROGRAM-ID. ORDVALID.
      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * ORDVALID: checks one order for ORDBATCH and says why it is
      * rejected. Called with the order and a VALRES answer area.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-MAX-QTY              PIC 9(5) VALUE 10000.
       01  WS-MAX-DISCOUNT         PIC 99   VALUE 50.
       LINKAGE SECTION.
           COPY ORDREC.
           COPY VALRES.
       PROCEDURE DIVISION USING ORDER-RECORD VALIDATION-RESULT.
       0000-VALIDATE.
           SET VAL-OK TO TRUE
           SET VAL-NO-REASON TO TRUE
           MOVE SPACES TO VAL-REASON-TEXT
           EVALUATE TRUE
               WHEN NOT (ORD-STANDARD OR ORD-EXPRESS OR ORD-RETURN)
                   SET VAL-BAD-TYPE TO TRUE
                   MOVE 'UNKNOWN ORDER TYPE' TO VAL-REASON-TEXT
               WHEN ORD-QTY NOT NUMERIC
               WHEN ORD-QTY = ZERO
               WHEN ORD-QTY > WS-MAX-QTY
                   SET VAL-BAD-QTY TO TRUE
                   MOVE 'QUANTITY OUT OF RANGE' TO VAL-REASON-TEXT
               WHEN ORD-UNIT-PRICE NOT NUMERIC
               WHEN ORD-UNIT-PRICE = ZERO
                   SET VAL-BAD-PRICE TO TRUE
                   MOVE 'MISSING UNIT PRICE' TO VAL-REASON-TEXT
               WHEN ORD-DISCOUNT-PCT NOT NUMERIC
               WHEN ORD-DISCOUNT-PCT > WS-MAX-DISCOUNT
                   SET VAL-BAD-DISCOUNT TO TRUE
                   MOVE 'DISCOUNT ABOVE 50 PERCENT' TO VAL-REASON-TEXT
           END-EVALUATE
           IF NOT VAL-NO-REASON
               SET VAL-REJECTED TO TRUE
           END-IF
           GOBACK.

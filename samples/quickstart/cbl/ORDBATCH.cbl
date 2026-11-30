       IDENTIFICATION DIVISION.
       PROGRAM-ID. ORDBATCH.
      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * ORDBATCH: reads ORDERS, has ORDVALID check each order, prices
      * the accepted ones and writes ORDRPT with batch totals.
      * Return code 4 when any order was rejected.
      *----------------------------------------------------------------
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ORDERS-FILE ASSIGN TO ORDERS
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-ORDERS-STATUS.
           SELECT REPORT-FILE ASSIGN TO ORDRPT
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
       DATA DIVISION.
       FILE SECTION.
       FD  ORDERS-FILE
           RECORDING MODE IS F.
           COPY ORDREC.
       FD  REPORT-FILE
           RECORDING MODE IS F.
       01  REPORT-RECORD           PIC X(80).
       WORKING-STORAGE SECTION.
       01  WS-ORDERS-STATUS        PIC XX.
           88  ORDERS-OK               VALUE '00'.
       01  WS-REPORT-STATUS        PIC XX.
       01  WS-SWITCHES.
           05  WS-EOF-SW           PIC X VALUE 'N'.
               88  END-OF-ORDERS       VALUE 'Y'.
       01  WS-LINE-AMOUNTS.
           05  WS-GROSS            PIC S9(9)V99 COMP-3.
           05  WS-DISCOUNT         PIC S9(9)V99 COMP-3.
           05  WS-NET              PIC S9(9)V99 COMP-3.
           05  WS-EXPRESS-FEE      PIC S9(5)V99 COMP-3 VALUE 12.50.
           COPY VALRES.
           COPY ORDTOT.
           COPY ORDRPT.
       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-OPEN-FILES
           PERFORM 2000-PROCESS-ORDER UNTIL END-OF-ORDERS
           PERFORM 8000-WRITE-TOTALS
           PERFORM 9000-CLOSE-FILES
           GOBACK.

       1000-OPEN-FILES.
           OPEN INPUT ORDERS-FILE
           IF NOT ORDERS-OK
               DISPLAY 'ORDBATCH: CANNOT OPEN ORDERS, STATUS '
                   WS-ORDERS-STATUS
               MOVE 16 TO RETURN-CODE
               GOBACK
           END-IF
           OPEN OUTPUT REPORT-FILE
           WRITE REPORT-RECORD FROM RPT-HEADER
           PERFORM 2100-READ-ORDER.

       2000-PROCESS-ORDER.
           ADD 1 TO TOT-READ
           CALL 'ORDVALID' USING ORDER-RECORD VALIDATION-RESULT
           IF VAL-OK
               PERFORM 3000-PRICE-ORDER
               ADD 1 TO TOT-ACCEPTED
               MOVE 'ACCEPTED' TO RPT-STATUS
               MOVE WS-NET TO RPT-NET
               MOVE SPACES TO RPT-REASON
           ELSE
               ADD 1 TO TOT-REJECTED
               MOVE 'REJECTED' TO RPT-STATUS
               MOVE ZERO TO RPT-NET
               MOVE VAL-REASON-TEXT TO RPT-REASON
           END-IF
           MOVE ORD-ID TO RPT-ORD-ID
           MOVE ORD-CUSTOMER TO RPT-CUSTOMER
           WRITE REPORT-RECORD FROM RPT-DETAIL
           PERFORM 2100-READ-ORDER.

       2100-READ-ORDER.
           READ ORDERS-FILE
               AT END SET END-OF-ORDERS TO TRUE
           END-READ.

       3000-PRICE-ORDER.
           COMPUTE WS-GROSS ROUNDED = ORD-QTY * ORD-UNIT-PRICE
           COMPUTE WS-DISCOUNT ROUNDED =
               WS-GROSS * ORD-DISCOUNT-PCT / 100
           COMPUTE WS-NET = WS-GROSS - WS-DISCOUNT
           EVALUATE TRUE
               WHEN ORD-EXPRESS
                   ADD WS-EXPRESS-FEE TO WS-NET
               WHEN ORD-RETURN
                   COMPUTE WS-GROSS = 0 - WS-GROSS
                   COMPUTE WS-DISCOUNT = 0 - WS-DISCOUNT
                   COMPUTE WS-NET = 0 - WS-NET
               WHEN OTHER
                   CONTINUE
           END-EVALUATE
           ADD WS-GROSS TO TOT-GROSS
           ADD WS-DISCOUNT TO TOT-DISCOUNT
           ADD WS-NET TO TOT-NET.

       8000-WRITE-TOTALS.
           MOVE 'ORDERS READ' TO RPT-TOT-LABEL
           MOVE TOT-READ TO RPT-TOT-COUNT
           MOVE ZERO TO RPT-TOT-AMOUNT
           WRITE REPORT-RECORD FROM RPT-TOTAL-LINE
           MOVE 'ACCEPTED / NET' TO RPT-TOT-LABEL
           MOVE TOT-ACCEPTED TO RPT-TOT-COUNT
           MOVE TOT-NET TO RPT-TOT-AMOUNT
           WRITE REPORT-RECORD FROM RPT-TOTAL-LINE
           MOVE 'REJECTED' TO RPT-TOT-LABEL
           MOVE TOT-REJECTED TO RPT-TOT-COUNT
           MOVE ZERO TO RPT-TOT-AMOUNT
           WRITE REPORT-RECORD FROM RPT-TOTAL-LINE
           MOVE 'DISCOUNT GIVEN' TO RPT-TOT-LABEL
           MOVE ZERO TO RPT-TOT-COUNT
           MOVE TOT-DISCOUNT TO RPT-TOT-AMOUNT
           WRITE REPORT-RECORD FROM RPT-TOTAL-LINE
           IF TOT-REJECTED > 0
               MOVE 4 TO RETURN-CODE
           END-IF.

       9000-CLOSE-FILES.
           CLOSE ORDERS-FILE REPORT-FILE.

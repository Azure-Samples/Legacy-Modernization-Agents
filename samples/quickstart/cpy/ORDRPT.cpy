      *----------------------------------------------------------------
      * Project Starforge quickstart demo estate.
      * Copyright (c) 2026 Microsoft Corporation and contributors.
      * MIT License; see LICENSE in the repository root.
      * ORDRPT: report lines (80 bytes each).
      *----------------------------------------------------------------
       01  RPT-HEADER.
           05  FILLER              PIC X(20) VALUE 'ORDER BATCH REPORT'.
           05  FILLER              PIC X(60) VALUE SPACES.
       01  RPT-DETAIL.
           05  RPT-ORD-ID          PIC X(8).
           05  FILLER              PIC X     VALUE SPACE.
           05  RPT-CUSTOMER        PIC X(6).
           05  FILLER              PIC X     VALUE SPACE.
           05  RPT-STATUS          PIC X(8).
           05  FILLER              PIC X     VALUE SPACE.
           05  RPT-NET             PIC Z,ZZZ,ZZ9.99-.
           05  FILLER              PIC X     VALUE SPACE.
           05  RPT-REASON          PIC X(30).
           05  FILLER              PIC X(11) VALUE SPACES.
       01  RPT-TOTAL-LINE.
           05  RPT-TOT-LABEL       PIC X(20).
           05  RPT-TOT-COUNT       PIC ZZZ,ZZ9.
           05  FILLER              PIC X(3)  VALUE SPACES.
           05  RPT-TOT-AMOUNT      PIC ZZ,ZZZ,ZZZ,ZZ9.99-.
           05  FILLER              PIC X(32) VALUE SPACES.

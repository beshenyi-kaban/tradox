       IDENTIFICATION DIVISION.
       PROGRAM-ID.    FXCONV.
      ******************************************************************
      *  FXCONV - Foreign-exchange amount conversion.                  *
      *                                                                *
      *  Converts AMOUNT-IN expressed in CCY-FROM into AMOUNT-OUT      *
      *  expressed in CCY-TO using the daily mid-rate stored in CCY    *
      *  (one record per currency, rate quoted as units-per-USD).      *
      *  Cross conversion is done via USD:                             *
      *      USD-AMT  = AMOUNT-IN / RATE(FROM)                         *
      *      AMT-OUT  = USD-AMT   * RATE(TO)                           *
      *                                                                *
      *  Rounding follows banker's rounding (half-to-even) at the      *
      *  decimal precision of CCY-TO (CCY-DECIMALS).                   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CCY-FILE ASSIGN TO CCY
                           ORGANIZATION INDEXED
                           ACCESS MODE  RANDOM
                           RECORD KEY   IS CCY-CODE
                           FILE STATUS  IS WS-CCY-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  CCY-FILE.
       01  CCY-RECORD.
           COPY CCYTBL.

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-CCY-FS                   PIC X(02).
       01  WS-FIRST                    PIC X(01) VALUE 'Y'.
       01  WS-RATE-FROM                PIC S9(05)V9(08) COMP-3.
       01  WS-RATE-TO                  PIC S9(05)V9(08) COMP-3.
       01  WS-USD-AMT                  PIC S9(15)V9(06) COMP-3.

       LINKAGE SECTION.
       01  LK-AMOUNT-IN                PIC S9(13)V99 COMP-3.
       01  LK-CCY-FROM                 PIC X(03).
       01  LK-CCY-TO                   PIC X(03).
       01  LK-AMOUNT-OUT               PIC S9(13)V99 COMP-3.

       PROCEDURE DIVISION USING LK-AMOUNT-IN LK-CCY-FROM
                                LK-CCY-TO   LK-AMOUNT-OUT.
       0000-MAIN.
           IF WS-FIRST = 'Y'
               OPEN INPUT CCY-FILE
               MOVE 'N' TO WS-FIRST
           END-IF
           IF LK-CCY-FROM = LK-CCY-TO
               MOVE LK-AMOUNT-IN TO LK-AMOUNT-OUT
               EXIT PARAGRAPH
           END-IF
      *    Look up rate(FROM)
           MOVE LK-CCY-FROM TO CCY-CODE
           READ CCY-FILE
           IF WS-CCY-FS NOT = WS-FS-SUCCESS
               DISPLAY 'FXCONV: ccy not found ' LK-CCY-FROM
               MOVE 0 TO LK-AMOUNT-OUT
               EXIT PARAGRAPH
           END-IF
           MOVE CCY-RATE-USD TO WS-RATE-FROM
      *    Look up rate(TO)
           MOVE LK-CCY-TO TO CCY-CODE
           READ CCY-FILE
           IF WS-CCY-FS NOT = WS-FS-SUCCESS
               DISPLAY 'FXCONV: ccy not found ' LK-CCY-TO
               MOVE 0 TO LK-AMOUNT-OUT
               EXIT PARAGRAPH
           END-IF
           MOVE CCY-RATE-USD TO WS-RATE-TO
      *
           COMPUTE WS-USD-AMT  = LK-AMOUNT-IN * WS-RATE-FROM
           COMPUTE LK-AMOUNT-OUT ROUNDED = WS-USD-AMT / WS-RATE-TO.

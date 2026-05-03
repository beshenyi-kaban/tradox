       IDENTIFICATION DIVISION.
       PROGRAM-ID.    GLPOST.
      ******************************************************************
      *  GLPOST - Append a balanced journal-entry batch to GLOUT.      *
      *                                                                *
      *  CALL 'GLPOST' USING LCMAST EVENT-TYPE AMOUNT                  *
      *                                                                *
      *  EVENT-TYPE drives account selection from the GLMAP table:     *
      *      'CONTLIA'  contingent liability   DR 91xxx / CR 81xxx     *
      *      'PAYOUT'   sight payment / draw   DR 12xxx / CR 11xxx     *
      *      'FEE'      fee income recognition DR 11xxx / CR 41xxx     *
      *                                                                *
      *  Both legs are written; the routine guarantees that every      *
      *  call produces a balanced two-line entry (sum DR = sum CR).    *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT GLOUT-FILE ASSIGN TO GLOUT
                             ORGANIZATION SEQUENTIAL
                             FILE STATUS  IS WS-GL-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  GLOUT-FILE   RECORDING MODE F.
       01  GL-OUT-RECORD.
           COPY GLPOST.

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-GL-FS                    PIC X(02).
       01  WS-FIRST                    PIC X(01) VALUE 'Y'.
       01  WS-BATCH                    PIC 9(12) VALUE 0.
       01  WS-JRNL                     PIC 9(16) VALUE 0.
       01  WS-DR-ACCT                  PIC X(10).
       01  WS-CR-ACCT                  PIC X(10).
       01  WS-FX-RATE                  PIC S9(05)V9(08) COMP-3 VALUE 1.
       01  WS-AMOUNT-BASE              PIC S9(13)V99 COMP-3.
       01  WS-TODAY                    PIC 9(08).

       LINKAGE SECTION.
       01  LK-LCMAST.
           COPY LCMAST.
       01  LK-EVENT-TYPE               PIC X(08).
       01  LK-AMOUNT                   PIC S9(13)V99 COMP-3.

       PROCEDURE DIVISION USING LK-LCMAST LK-EVENT-TYPE LK-AMOUNT.
       0000-MAIN.
           IF WS-FIRST = 'Y'
               OPEN EXTEND GLOUT-FILE
               MOVE 'N' TO WS-FIRST
               ACCEPT WS-TODAY FROM DATE YYYYMMDD
           END-IF
           ADD 1 TO WS-BATCH
           ADD 1 TO WS-JRNL
           PERFORM 1000-PICK-ACCOUNTS
      *    Convert to base ccy via FXCONV (if needed)
           IF LC-CURRENCY = 'USD'
               MOVE LK-AMOUNT TO WS-AMOUNT-BASE
               MOVE 1.00000000 TO WS-FX-RATE
           ELSE
               CALL 'FXCONV' USING LK-AMOUNT
                                   LC-CURRENCY
                                   'USD'
                                   WS-AMOUNT-BASE
           END-IF
      *    Debit leg
           MOVE WS-BATCH        TO GL-BATCH-ID
           MOVE WS-JRNL         TO GL-JRNL-ID
           MOVE 1               TO GL-LINE-NO
           MOVE WS-DR-ACCT      TO GL-ACCOUNT
           MOVE 'D'             TO GL-DR-CR
           MOVE LK-AMOUNT       TO GL-AMOUNT
           MOVE LC-CURRENCY     TO GL-CURRENCY
           MOVE WS-FX-RATE      TO GL-FX-RATE
           MOVE WS-AMOUNT-BASE  TO GL-AMOUNT-BASE
           MOVE WS-TODAY        TO GL-VALUE-DATE GL-EFFECTIVE-DATE
           MOVE LC-NUMBER       TO GL-LC-NUMBER
           MOVE LK-EVENT-TYPE   TO GL-NARRATIVE
           WRITE GL-OUT-RECORD
      *    Credit leg
           MOVE 2               TO GL-LINE-NO
           MOVE WS-CR-ACCT      TO GL-ACCOUNT
           MOVE 'C'             TO GL-DR-CR
           WRITE GL-OUT-RECORD.

       1000-PICK-ACCOUNTS.
           EVALUATE LK-EVENT-TYPE
               WHEN 'CONTLIA'
                   MOVE '9100000000' TO WS-DR-ACCT
                   MOVE '8100000000' TO WS-CR-ACCT
               WHEN 'PAYOUT'
                   MOVE '1200000000' TO WS-DR-ACCT
                   MOVE '1100000000' TO WS-CR-ACCT
               WHEN 'FEE'
                   MOVE '1100000000' TO WS-DR-ACCT
                   MOVE '4100000000' TO WS-CR-ACCT
           END-EVALUATE.

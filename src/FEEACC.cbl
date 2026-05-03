       IDENTIFICATION DIVISION.
       PROGRAM-ID.    FEEACC.
      ******************************************************************
      *  FEEACC - Daily commitment-fee accrual on outstanding LCs.     *
      *                                                                *
      *  Day-count convention: actual/360.                             *
      *  Daily accrual = OUTSTANDING * COMMIT-FEE-BPS / 10000 / 360    *
      *                                                                *
      *  Quarterly fees (issuance commission portion held back at      *
      *  issuance) are released on quarter-end.  Quarter-ends are the  *
      *  last calendar day of Mar / Jun / Sep / Dec.                   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  DYNAMIC
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-FS                       PIC X(02).
       01  WS-EOF                      PIC X(01) VALUE 'N'.
           88  EOF-MAST                     VALUE 'Y'.
       01  WS-TODAY                    PIC 9(08).
       01  WS-MM                       PIC 9(02).
       01  WS-DD                       PIC 9(02).
       01  WS-DAILY                    PIC S9(13)V99 COMP-3.
       01  WS-IS-QEND                  PIC X(01) VALUE 'N'.
       01  WS-ACCRUED                  PIC S9(13)V99 COMP-3.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN I-O LCMAST-FILE
           ACCEPT WS-TODAY FROM DATE YYYYMMDD
           MOVE WS-TODAY(5:2) TO WS-MM
           MOVE WS-TODAY(7:2) TO WS-DD
           PERFORM 1000-CHECK-QEND
           MOVE LOW-VALUES TO LC-NUMBER
           START LCMAST-FILE KEY > LC-NUMBER
           PERFORM UNTIL EOF-MAST
               READ LCMAST-FILE NEXT
                   AT END SET EOF-MAST TO TRUE
                   NOT AT END PERFORM 2000-ACCRUE-ONE
               END-READ
           END-PERFORM
           CLOSE LCMAST-FILE
           GOBACK.

       1000-CHECK-QEND.
           EVALUATE TRUE
               WHEN WS-MM = 03 AND WS-DD = 31
                   MOVE 'Y' TO WS-IS-QEND
               WHEN WS-MM = 06 AND WS-DD = 30
                   MOVE 'Y' TO WS-IS-QEND
               WHEN WS-MM = 09 AND WS-DD = 30
                   MOVE 'Y' TO WS-IS-QEND
               WHEN WS-MM = 12 AND WS-DD = 31
                   MOVE 'Y' TO WS-IS-QEND
           END-EVALUATE.

       2000-ACCRUE-ONE.
           IF NOT (LC-ISSUED OR LC-AMENDED OR LC-DRAWN)
               EXIT PARAGRAPH
           END-IF
           IF LC-OUTSTANDING NOT > 0
               EXIT PARAGRAPH
           END-IF
           COMPUTE WS-DAILY ROUNDED =
               LC-OUTSTANDING * LC-COMMIT-FEE-BPS / 10000 / 360
           ADD WS-DAILY TO LC-COMMIT-FEE-ACCR
           REWRITE LCMAST-RECORD
           IF WS-IS-QEND = 'Y'
               MOVE LC-COMMIT-FEE-ACCR TO WS-ACCRUED
               CALL 'GLPOST' USING LCMAST-RECORD 'FEE' WS-ACCRUED
               MOVE 0 TO LC-COMMIT-FEE-ACCR
               REWRITE LCMAST-RECORD
           END-IF.

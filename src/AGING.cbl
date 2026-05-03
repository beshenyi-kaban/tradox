       IDENTIFICATION DIVISION.
       PROGRAM-ID.    AGING.
      ******************************************************************
      *  AGING - Produce LC aging report by days to expiry.            *
      *                                                                *
      *  Buckets (calendar days from today to expiry, based on the     *
      *  payment due date for deferred / acceptance credits):          *
      *                                                                *
      *      <= 0       : EXPIRED                                      *
      *      1 - 30     : 0-30                                         *
      *      31 - 60    : 31-60                                        *
      *      61 - 90    : 61-90                                        *
      *      > 90       : 90+                                          *
      *                                                                *
      *  Output: PRTOUT, line-printer 132-col.                         *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  DYNAMIC
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-FS.
           SELECT PRT-FILE    ASSIGN TO PRTOUT
                              ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.
       FD  PRT-FILE   RECORDING MODE F.
       01  PRT-LINE                    PIC X(132).

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-FS                       PIC X(02).
       01  WS-EOF                      PIC X(01) VALUE 'N'.
           88  EOF-MAST                     VALUE 'Y'.
       01  WS-TODAY                    PIC 9(08).
       01  WS-DAYS                     PIC S9(05) COMP.
       01  WS-BUCKETS.
           05  WS-EXPIRED              PIC 9(07) COMP-3 VALUE 0.
           05  WS-B-0030               PIC 9(07) COMP-3 VALUE 0.
           05  WS-B-3160               PIC 9(07) COMP-3 VALUE 0.
           05  WS-B-6190               PIC 9(07) COMP-3 VALUE 0.
           05  WS-B-90PLUS             PIC 9(07) COMP-3 VALUE 0.
       01  WS-AMTS.
           05  WS-A-EXP                PIC S9(15)V99 COMP-3 VALUE 0.
           05  WS-A-0030               PIC S9(15)V99 COMP-3 VALUE 0.
           05  WS-A-3160               PIC S9(15)V99 COMP-3 VALUE 0.
           05  WS-A-6190               PIC S9(15)V99 COMP-3 VALUE 0.
           05  WS-A-90PLUS             PIC S9(15)V99 COMP-3 VALUE 0.
       01  WS-DETAIL.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  D-LC                    PIC X(16).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  D-CCY                   PIC X(03).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  D-AMT                   PIC Z(13)9.99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  D-DAYS                  PIC ZZZZZ9.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  D-BUCKET                PIC X(10).
           05  FILLER                  PIC X(80) VALUE SPACES.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  LCMAST-FILE
                OUTPUT PRT-FILE
           ACCEPT WS-TODAY FROM DATE YYYYMMDD
           PERFORM 1000-HEADER
           MOVE LOW-VALUES TO LC-NUMBER
           START LCMAST-FILE KEY > LC-NUMBER
           PERFORM UNTIL EOF-MAST
               READ LCMAST-FILE NEXT
                   AT END SET EOF-MAST TO TRUE
                   NOT AT END PERFORM 2000-ROW
               END-READ
           END-PERFORM
           PERFORM 3000-TOTALS
           CLOSE LCMAST-FILE PRT-FILE
           GOBACK.

       1000-HEADER.
           MOVE SPACES TO PRT-LINE
           STRING 'TRADOX  --  LC AGING AS OF ' WS-TODAY
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE
           MOVE SPACES TO PRT-LINE
           STRING 'LC NUMBER         CCY    OUTSTANDING        DAYS '
                  ' BUCKET'
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE.

       2000-ROW.
           IF NOT (LC-ISSUED OR LC-AMENDED OR LC-DRAWN)
               EXIT PARAGRAPH
           END-IF
           COMPUTE WS-DAYS =
                FUNCTION INTEGER-OF-DATE(LC-EXPIRY-DATE)
              - FUNCTION INTEGER-OF-DATE(WS-TODAY)
           EVALUATE TRUE
               WHEN WS-DAYS <= 0
                   ADD 1                TO WS-EXPIRED
                   ADD LC-OUTSTANDING   TO WS-A-EXP
                   MOVE 'EXPIRED'       TO D-BUCKET
               WHEN WS-DAYS > 30
                   ADD 1                TO WS-B-0030
                   ADD LC-OUTSTANDING   TO WS-A-0030
                   MOVE '0-30'          TO D-BUCKET
               WHEN WS-DAYS > 60
                   ADD 1                TO WS-B-3160
                   ADD LC-OUTSTANDING   TO WS-A-3160
                   MOVE '31-60'         TO D-BUCKET
               WHEN WS-DAYS > 90
                   ADD 1                TO WS-B-6190
                   ADD LC-OUTSTANDING   TO WS-A-6190
                   MOVE '61-90'         TO D-BUCKET
               WHEN OTHER
                   ADD 1                TO WS-B-90PLUS
                   ADD LC-OUTSTANDING   TO WS-A-90PLUS
                   MOVE '90+'           TO D-BUCKET
           END-EVALUATE
           MOVE LC-NUMBER       TO D-LC
           MOVE LC-CURRENCY     TO D-CCY
           MOVE LC-OUTSTANDING  TO D-AMT
           MOVE WS-DAYS         TO D-DAYS
           MOVE WS-DETAIL       TO PRT-LINE
           WRITE PRT-LINE.

       3000-TOTALS.
           MOVE SPACES TO PRT-LINE
           STRING 'EXPIRED CT=' WS-EXPIRED ' AMT=' WS-A-EXP
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE
           MOVE SPACES TO PRT-LINE
           STRING ' 0-30 CT=' WS-B-0030  ' AMT=' WS-A-0030
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE
           MOVE SPACES TO PRT-LINE
           STRING '31-60 CT=' WS-B-3160  ' AMT=' WS-A-3160
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE
           MOVE SPACES TO PRT-LINE
           STRING '61-90 CT=' WS-B-6190  ' AMT=' WS-A-6190
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE
           MOVE SPACES TO PRT-LINE
           STRING ' 90+  CT=' WS-B-90PLUS ' AMT=' WS-A-90PLUS
               DELIMITED BY SIZE INTO PRT-LINE
           WRITE PRT-LINE.

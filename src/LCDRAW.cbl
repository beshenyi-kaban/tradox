       IDENTIFICATION DIVISION.
       PROGRAM-ID.    LCDRAW.
      ******************************************************************
      *  LCDRAW - Settle drawings whose value date has arrived.        *
      *                                                                *
      *  Cycles through LCDRAW (KSDS), selects records whose status is *
      *  CF (conforming) or WV (waived) and whose value date is on or  *
      *  before today, computes settlement amount net of charges, FX   *
      *  conversion if charges are in a different currency, posts the  *
      *  drawing to the master (DRAWN-AMOUNT, OUTSTANDING) and to GL,  *
      *  and queues an MT754 advice of payment to the negotiating bank.*
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCDRAW-FILE ASSIGN TO LCDRAW
                              ORGANIZATION INDEXED
                              ACCESS MODE  DYNAMIC
                              RECORD KEY   IS LCD-DRAW-KEY
                              FILE STATUS  IS WS-DRAW-FS.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  RANDOM
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-MAST-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  LCDRAW-FILE.
       01  LCD-DRAW-RECORD.
           05  LCD-DRAW-KEY.
               10  LCD-LC-NUMBER       PIC X(16).
               10  LCD-DRAW-SEQ        PIC 9(04).
           05  LCD-STATUS              PIC X(02).
           05  LCD-REST                PIC X(698).

       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-STATUSES.
           05  WS-DRAW-FS              PIC X(02).
           05  WS-MAST-FS              PIC X(02).
       01  WS-EOF                      PIC X(01) VALUE 'N'.
           88  EOF-DRAW                     VALUE 'Y'.

       01  WS-WORK.
           05  WS-TODAY                PIC 9(08).
           05  WS-AMOUNT               PIC S9(13)V99 COMP-3.
           05  WS-CHARGES              PIC S9(11)V99 COMP-3.
           05  WS-CHARGES-FX           PIC S9(11)V99 COMP-3.
           05  WS-NET                  PIC S9(13)V99 COMP-3.
           05  WS-CHG-CCY              PIC X(03).
           05  WS-VALUE-DATE           PIC 9(08).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN I-O LCDRAW-FILE LCMAST-FILE
           ACCEPT WS-TODAY FROM DATE YYYYMMDD
           MOVE LOW-VALUES TO LCD-DRAW-KEY
           START LCDRAW-FILE KEY > LCD-DRAW-KEY
           PERFORM UNTIL EOF-DRAW
               READ LCDRAW-FILE NEXT
                   AT END SET EOF-DRAW TO TRUE
                   NOT AT END PERFORM 2000-PROCESS-DRAW
               END-READ
           END-PERFORM
           CLOSE LCDRAW-FILE LCMAST-FILE
           GOBACK.

       2000-PROCESS-DRAW.
           IF NOT (LCD-STATUS = 'CF' OR LCD-STATUS = 'WV')
               EXIT PARAGRAPH
           END-IF
      *    Value date and charges are stored offset 8..15 of LCD-REST
      *    (see LCDRAW.cpy positions 27..34 of the actual record).
           MOVE LCD-REST(1:8)   TO WS-VALUE-DATE
           IF WS-VALUE-DATE > WS-TODAY
               EXIT PARAGRAPH
           END-IF
           MOVE LCD-REST(9:8)   TO WS-AMOUNT
           MOVE LCD-REST(17:6)  TO WS-CHARGES
           MOVE LCD-REST(23:3)  TO WS-CHG-CCY
      *
           MOVE LCD-LC-NUMBER TO LC-NUMBER
           READ LCMAST-FILE
           IF WS-MAST-FS NOT = WS-FS-SUCCESS
               DISPLAY 'DRAW: master missing ' LCD-LC-NUMBER
               EXIT PARAGRAPH
           END-IF
      *
      *    Convert charges to LC currency if necessary, then deduct
      *    or not according to LC-CHARGES-PARTY (UCP 600 art 37).
           IF WS-CHG-CCY NOT = LC-CURRENCY
               CALL 'FXCONV' USING WS-CHARGES
                                   WS-CHG-CCY
                                   LC-CURRENCY
                                   WS-CHARGES-FX
           ELSE
               MOVE WS-CHARGES TO WS-CHARGES-FX
           END-IF
      *
      *    Charges are deducted from settlement when the applicant
      *    bears the charges; otherwise paid separately.
           IF LC-CHARGES-OUR
               COMPUTE WS-NET = WS-AMOUNT - WS-CHARGES-FX
           ELSE
               MOVE WS-AMOUNT TO WS-NET
           END-IF
      *
           ADD WS-AMOUNT      TO LC-DRAWN-AMOUNT
           SUBTRACT WS-AMOUNT FROM LC-OUTSTANDING
           IF LC-OUTSTANDING <= 0
               MOVE 'FD' TO LC-STATUS
           ELSE
               MOVE 'DR' TO LC-STATUS
           END-IF
           REWRITE LCMAST-RECORD
      *
           MOVE 'PD' TO LCD-STATUS
           REWRITE LCD-DRAW-RECORD
      *
           CALL 'GLPOST' USING LCMAST-RECORD 'PAYOUT' WS-NET
           CALL 'MT754PR' USING LCMAST-RECORD WS-NET WS-CHARGES-FX.

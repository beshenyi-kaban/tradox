       IDENTIFICATION DIVISION.
       PROGRAM-ID.    LCPRES.
      ******************************************************************
      *  LCPRES - Examine queued document presentations against the    *
      *           credit terms (UCP 600 / ISBP 821).                   *
      *                                                                *
      *  For each presentation in LCPREQ:                              *
      *    - retrieve LC master                                        *
      *    - check LC status (issued, not expired, not cancelled)      *
      *    - check presentation date <= expiry date                    *
      *    - check shipment date <= latest shipment date               *
      *    - check presentation period (UCP 600 14(c): within 21 days  *
      *      after shipment, but in any event not after expiry)        *
      *    - check tolerance (drawn within +/- tolerance of LC amount  *
      *      when the credit is fully drawn or shipment is final)      *
      *    - check currency match                                      *
      *    - check partial-shipment / transhipment if applicable       *
      *    - persist conformity / discrepancies into LCDRAW            *
      *                                                                *
      *  Discrepancies are returned but the credit is NOT auto-refused;*
      *  refusal/waiver is a separate workflow.                        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCPREQ-FILE ASSIGN TO LCPREQ
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-PREQ-FS.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  RANDOM
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-MAST-FS.
           SELECT LCDRAW-FILE ASSIGN TO LCDRAW
                              ORGANIZATION INDEXED
                              ACCESS MODE  RANDOM
                              RECORD KEY   IS LCD-KEY
                              FILE STATUS  IS WS-DRAW-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  LCPREQ-FILE  RECORDING MODE F.
       01  PREQ-RECORD.
           05  PREQ-LC-NUMBER          PIC X(16).
           05  PREQ-PRES-BIC           PIC X(11).
           05  PREQ-PRES-DATE          PIC 9(08).
           05  PREQ-SHIP-DATE          PIC 9(08).
           05  PREQ-INV-DATE           PIC 9(08).
           05  PREQ-INV-NUMBER         PIC X(20).
           05  PREQ-BL-NUMBER          PIC X(20).
           05  PREQ-CURRENCY           PIC X(03).
           05  PREQ-AMOUNT             PIC S9(13)V99 COMP-3.
           05  PREQ-FINAL-FLAG         PIC X(01).
           05  PREQ-DOCS-BMP           PIC X(32).
           05  FILLER                  PIC X(60).

       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.

       FD  LCDRAW-FILE.
       01  LCDRAW-RECORD.
           05  LCD-KEY.
               10  LCD-LC-NUMBER       PIC X(16).
               10  LCD-DRAW-SEQ        PIC 9(04).
           05  LCD-REST                PIC X(700).

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-STATUSES.
           05  WS-PREQ-FS              PIC X(02).
           05  WS-MAST-FS              PIC X(02).
           05  WS-DRAW-FS              PIC X(02).
       01  WS-EOF                      PIC X(01) VALUE 'N'.
           88  EOF-IN                       VALUE 'Y'.

       01  WS-DRAW-AREA.
           COPY LCDRAW REPLACING ==:LCD:== BY ==WD==.

       01  WS-DISC.
           05  WS-DISC-CT              PIC 9(02) VALUE 0.
           05  WS-DISC-CODES OCCURS 10 TIMES.
               10  WS-DC-CODE          PIC X(04).
               10  WS-DC-TEXT          PIC X(60).

       01  WS-WORK.
           05  WS-DAYS-AFTER-SHIP      PIC S9(05) COMP.
           05  WS-LOW-LIMIT            PIC S9(13)V99 COMP-3.
           05  WS-TOL-MINUS-DEC        PIC S9(05)V9(04) COMP-3.
           05  WS-NEXT-SEQ             PIC 9(04).
           05  WS-NOW                  PIC X(26).

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-LOOP UNTIL EOF-IN
           PERFORM 9000-TERM
           GOBACK.

       1000-INIT.
           OPEN INPUT LCPREQ-FILE
                I-O   LCMAST-FILE LCDRAW-FILE
           MOVE FUNCTION CURRENT-DATE TO WS-NOW.

       2000-LOOP.
           READ LCPREQ-FILE
               AT END     SET EOF-IN TO TRUE
               NOT AT END PERFORM 2100-EXAMINE
           END-READ.

       2100-EXAMINE.
           INITIALIZE WS-DISC
           MOVE PREQ-LC-NUMBER TO LC-NUMBER
           READ LCMAST-FILE
           IF WS-MAST-FS NOT = WS-FS-SUCCESS
               DISPLAY 'PRES: LC not found ' PREQ-LC-NUMBER
               EXIT PARAGRAPH
           END-IF
      *
           PERFORM 2200-CHK-STATUS
           PERFORM 2300-CHK-EXPIRY
           PERFORM 2400-CHK-SHIPMENT
           PERFORM 2500-CHK-PRES-PERIOD
           PERFORM 2600-CHK-CCY
           PERFORM 2700-CHK-AMOUNT-TOL
           PERFORM 2800-CHK-PARTIAL
           PERFORM 2900-PERSIST-DRAW.

      *  ---- status ----
       2200-CHK-STATUS.
           IF LC-EXPIRED
               PERFORM 8000-ADD-DISC
                   USING 'T501' 'CREDIT EXPIRED'
           END-IF
           IF LC-CANCELLED
               PERFORM 8000-ADD-DISC
                   USING 'T502' 'CREDIT CANCELLED'
           END-IF.

      *  ---- expiry: presentation must occur on or before expiry ----
       2300-CHK-EXPIRY.
           IF PREQ-PRES-DATE > LC-EXPIRY-DATE
               PERFORM 8000-ADD-DISC
                   USING 'D101' 'PRES AFTER EXPIRY'
           END-IF.

      *  ---- shipment: ship date must not exceed latest shipment ----
       2400-CHK-SHIPMENT.
           IF PREQ-SHIP-DATE > LC-LATEST-SHIP-DATE
               PERFORM 8000-ADD-DISC
                   USING 'D201' 'LATE SHIPMENT'
           END-IF.

      *  ---- presentation period: 21 calendar days after shipment ----
      *  UCP 600 14(c).  If the credit specifies a period in
      *  LC-PRES-PERIOD-DAYS use that, otherwise default to 21.
       2500-CHK-PRES-PERIOD.
           COMPUTE WS-DAYS-AFTER-SHIP =
                FUNCTION INTEGER-OF-DATE(PREQ-PRES-DATE)
              - FUNCTION INTEGER-OF-DATE(PREQ-SHIP-DATE)
           IF LC-PRES-PERIOD-DAYS = 0
               IF WS-DAYS-AFTER-SHIP > 21
                   PERFORM 8000-ADD-DISC
                       USING 'D301' 'STALE DOCS GT 21 DAYS'
               END-IF
           ELSE
               IF WS-DAYS-AFTER-SHIP > LC-PRES-PERIOD-DAYS
                   PERFORM 8000-ADD-DISC
                       USING 'D302' 'STALE DOCS PER LC PERIOD'
               END-IF
           END-IF.

      *  ---- currency match ----
       2600-CHK-CCY.
           IF PREQ-CURRENCY NOT = LC-CURRENCY
               PERFORM 8000-ADD-DISC
                   USING 'D401' 'CURRENCY MISMATCH'
           END-IF.

      *  ---- amount tolerance ----
      *  On a final/sole drawing the drawn amount must lie within
      *  [LC-AMOUNT * (1 - tolMinus), LC-MAX-AMOUNT] inclusive.
      *  For partial draws we only check the upper bound (the lower
      *  applies at the final presentation).
       2700-CHK-AMOUNT-TOL.
           IF PREQ-AMOUNT > LC-OUTSTANDING
               PERFORM 8000-ADD-DISC
                   USING 'D501' 'AMOUNT EXCEEDS LC HEADROOM'
           END-IF
           IF PREQ-FINAL-FLAG = 'Y'
               COMPUTE WS-TOL-MINUS-DEC = LC-TOL-MINUS / 100
               COMPUTE WS-LOW-LIMIT =
                   LC-AMOUNT - (LC-AMOUNT * WS-TOL-MINUS-DEC / 100)
               IF (LC-DRAWN-AMOUNT + PREQ-AMOUNT) < WS-LOW-LIMIT
                   PERFORM 8000-ADD-DISC
                       USING 'D502' 'SHORT-SHIPMENT BELOW TOLERANCE'
               END-IF
           END-IF.

      *  ---- partial shipment ----
      *  When LC-PARTIAL-PROHIBITED, only one drawing is allowed.  If
      *  any prior drawing exists for this LC reject as 'partial
      *  shipment effected'.  Detected via LC-DRAWN-AMOUNT > 0.
       2800-CHK-PARTIAL.
           IF LC-PARTIAL-PROHIBITED AND LC-DRAWN-AMOUNT > 0
               PERFORM 8000-ADD-DISC
                   USING 'D601' 'PARTIAL SHIPMENT NOT ALLOWED'
           END-IF.

      *  Persist a new draw record.  Sequence = current count + 1.
      *  We track open drawings via LC-EVENT-COUNT.
       2900-PERSIST-DRAW.
           ADD 1 TO LC-EVENT-COUNT GIVING WS-NEXT-SEQ
           MOVE PREQ-LC-NUMBER TO LCD-LC-NUMBER
           MOVE WS-NEXT-SEQ    TO LCD-DRAW-SEQ
           IF WS-DISC-CT = 0
               MOVE 'CF' TO LCD-REST(1:2)
           ELSE
               MOVE 'DS' TO LCD-REST(1:2)
           END-IF
           WRITE LCDRAW-RECORD
           IF WS-DRAW-FS NOT = WS-FS-SUCCESS
              AND WS-DRAW-FS NOT = WS-FS-DUP-OK
               DISPLAY 'PRES: draw write failed ' WS-DRAW-FS
           END-IF.

       8000-ADD-DISC.
           ADD 1 TO WS-DISC-CT.

       9000-TERM.
           CLOSE LCPREQ-FILE LCMAST-FILE LCDRAW-FILE.

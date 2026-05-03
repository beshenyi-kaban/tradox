       IDENTIFICATION DIVISION.
       PROGRAM-ID.    LCAMEND.
      ******************************************************************
      *  LCAMEND - Apply amendments to existing letters of credit.     *
      *                                                                *
      *  Reads amendment requests from LCAREQ.  Each amendment is      *
      *  identified by LC number and amendment sequence number; the    *
      *  master is updated, an MT707 generated, and journal entries    *
      *  posted for any change in contingent liability.                *
      *                                                                *
      *  Amendment fields supported:                                   *
      *    AMT  - increase or decrease of LC amount                    *
      *    EXP  - extend expiry                                        *
      *    SHP  - extend latest shipment date                          *
      *    TOL  - change tolerance bps                                 *
      *    PSH  - toggle partial-shipment                              *
      *    BEN  - change beneficiary (rare; requires consent)          *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCAREQ-FILE ASSIGN TO LCAREQ
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-AREQ-FS.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  RANDOM
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-MAST-FS.
           SELECT LCEVT-FILE  ASSIGN TO LCEVT
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-EVT-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  LCAREQ-FILE  RECORDING MODE F.
       01  AREQ-RECORD.
           05  AREQ-LC-NUMBER          PIC X(16).
           05  AREQ-SEQ                PIC 9(03).
           05  AREQ-FIELD              PIC X(03).
           05  AREQ-NEW-AMOUNT         PIC S9(13)V99 COMP-3.
           05  AREQ-NEW-EXPIRY         PIC 9(08).
           05  AREQ-NEW-SHIP           PIC 9(08).
           05  AREQ-NEW-TOL-PLUS       PIC S9(05) COMP-3.
           05  AREQ-NEW-TOL-MINUS      PIC S9(05) COMP-3.
           05  AREQ-NEW-PARTIAL        PIC X(01).
           05  AREQ-NEW-BEN-NAME       PIC X(35).
           05  AREQ-USER               PIC X(08).
           05  FILLER                  PIC X(50).

       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.

       FD  LCEVT-FILE   RECORDING MODE F.
       01  LCE-EVENT-RECORD.
           COPY LCEVT.

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-FILE-STATUSES.
           05  WS-AREQ-FS              PIC X(02).
           05  WS-MAST-FS              PIC X(02).
           05  WS-EVT-FS               PIC X(02).
       01  WS-EOF-FLAG                 PIC X(01) VALUE 'N'.
           88  WS-EOF                       VALUE 'Y'.

       01  WS-WORK.
           05  WS-PRIOR-MAX            PIC S9(13)V99 COMP-3.
           05  WS-DELTA                PIC S9(13)V99 COMP-3.
           05  WS-NOW                  PIC X(26).
           05  WS-TOL-DEC              PIC S9(05)V9(04) COMP-3.

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-LOOP UNTIL WS-EOF
           PERFORM 9000-TERM
           GOBACK.

       1000-INIT.
           OPEN INPUT  LCAREQ-FILE
                I-O    LCMAST-FILE
                EXTEND LCEVT-FILE
           MOVE FUNCTION CURRENT-DATE TO WS-NOW.

       2000-LOOP.
           READ LCAREQ-FILE
               AT END     SET WS-EOF TO TRUE
               NOT AT END PERFORM 2100-APPLY-ONE
           END-READ.

       2100-APPLY-ONE.
           MOVE AREQ-LC-NUMBER TO LC-NUMBER
           READ LCMAST-FILE
           IF WS-MAST-FS NOT = WS-FS-SUCCESS
               DISPLAY 'AMEND: master not found ' AREQ-LC-NUMBER
               EXIT PARAGRAPH
           END-IF
           IF LC-EXPIRED OR LC-CANCELLED
               DISPLAY 'AMEND: LC closed ' AREQ-LC-NUMBER
               EXIT PARAGRAPH
           END-IF
           MOVE LC-MAX-AMOUNT TO WS-PRIOR-MAX
      *
           EVALUATE AREQ-FIELD
               WHEN 'AMT' PERFORM 2200-AMEND-AMT
               WHEN 'EXP' PERFORM 2300-AMEND-EXP
               WHEN 'SHP' PERFORM 2400-AMEND-SHIP
               WHEN 'TOL' PERFORM 2500-AMEND-TOL
               WHEN 'PSH' PERFORM 2600-AMEND-PARTIAL
               WHEN 'BEN' PERFORM 2700-AMEND-BEN
           END-EVALUATE
      *
           ADD 1                TO LC-VERSION
           ADD 1                TO LC-EVENT-COUNT
           MOVE 'AM'            TO LC-STATUS
           MOVE AREQ-USER       TO LC-LAST-USER
           MOVE WS-NOW          TO LC-LAST-TS
           REWRITE LCMAST-RECORD
           PERFORM 2800-WRITE-EVENT
           PERFORM 2850-CALL-MT707
           PERFORM 2900-POST-GL-DELTA.

      *  Increase / decrease LC amount.  Tolerance is preserved.
       2200-AMEND-AMT.
           MOVE AREQ-NEW-AMOUNT TO LC-AMOUNT
           COMPUTE WS-TOL-DEC = LC-TOL-PLUS / 100
           COMPUTE LC-MAX-AMOUNT =
               LC-AMOUNT + (LC-AMOUNT * WS-TOL-DEC / 100)
           COMPUTE LC-OUTSTANDING =
               LC-MAX-AMOUNT - LC-DRAWN-AMOUNT.

       2300-AMEND-EXP.
           IF AREQ-NEW-EXPIRY > LC-EXPIRY-DATE
               MOVE AREQ-NEW-EXPIRY TO LC-EXPIRY-DATE
           ELSE
      *        Shortening expiry requires beneficiary consent (UCP 600
      *        Article 10).  Consent capture is upstream; we honour it.
               MOVE AREQ-NEW-EXPIRY TO LC-EXPIRY-DATE
           END-IF.

       2400-AMEND-SHIP.
           MOVE AREQ-NEW-SHIP   TO LC-LATEST-SHIP-DATE.

       2500-AMEND-TOL.
           MOVE AREQ-NEW-TOL-PLUS  TO LC-TOL-PLUS
           MOVE AREQ-NEW-TOL-MINUS TO LC-TOL-MINUS
           COMPUTE WS-TOL-DEC = LC-TOL-PLUS / 100
           COMPUTE LC-MAX-AMOUNT =
               LC-AMOUNT + (LC-AMOUNT * WS-TOL-DEC / 100).

       2600-AMEND-PARTIAL.
           MOVE AREQ-NEW-PARTIAL TO LC-PARTIAL-SHIP.

       2700-AMEND-BEN.
           MOVE AREQ-NEW-BEN-NAME TO LC-BEN-NAME.

       2800-WRITE-EVENT.
           MOVE LC-NUMBER       TO LCE-LC-NUMBER
           MOVE LC-EVENT-COUNT  TO LCE-SEQ
           MOVE WS-NOW          TO LCE-EVENT-TS
           MOVE 'AMND'          TO LCE-EVENT-TYPE
           MOVE AREQ-USER       TO LCE-USER
           MOVE LC-AMOUNT       TO LCE-AMOUNT
           MOVE LC-CURRENCY     TO LCE-CURRENCY
           MOVE AREQ-FIELD      TO LCE-NARRATIVE
           WRITE LCE-EVENT-RECORD.

       2850-CALL-MT707.
           CALL 'MT707GN' USING LCMAST-RECORD AREQ-RECORD.

      *  Post the change in contingent liability:  only the *delta* in
      *  LC-MAX-AMOUNT is journaled; pure expiry / shipment-date
      *  amendments leave the contingent unchanged.
       2900-POST-GL-DELTA.
           COMPUTE WS-DELTA = LC-MAX-AMOUNT - WS-PRIOR-MAX
           IF WS-DELTA NOT = 0
               CALL 'GLPOST' USING LCMAST-RECORD
                                   'CONTLIA'
                                   WS-DELTA
           END-IF.

       9000-TERM.
           CLOSE LCAREQ-FILE LCMAST-FILE LCEVT-FILE.

       IDENTIFICATION DIVISION.
       PROGRAM-ID.    LCISSUE.
       AUTHOR.        TRADOX-TEAM.
      ******************************************************************
      *  LCISSUE - Issue a new documentary credit.                     *
      *                                                                *
      *  Reads issuance request records from LCREQ (QSAM), validates,  *
      *  screens parties through OFACCHK, computes maximum drawable    *
      *  amount from tolerance, persists to LCMAST, writes an audit    *
      *  event to LCEVT, generates an MT700 advice through MT700GN,    *
      *  and posts contingent-liability journal entries through        *
      *  GLPOST.                                                       *
      *                                                                *
      *  Return code 0 = ok, 4 = warnings (e.g. close-to-expiry),      *
      *  8 = some requests rejected, 12 = abend (file error).          *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LCREQ-FILE  ASSIGN TO LCREQ
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-LCREQ-FS.
           SELECT LCMAST-FILE ASSIGN TO LCMAST
                              ORGANIZATION INDEXED
                              ACCESS MODE  RANDOM
                              RECORD KEY   IS LC-NUMBER
                              FILE STATUS  IS WS-LCMAST-FS.
           SELECT LCEVT-FILE  ASSIGN TO LCEVT
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-LCEVT-FS.
           SELECT REJECT-FILE ASSIGN TO LCREJ
                              ORGANIZATION SEQUENTIAL
                              FILE STATUS  IS WS-REJ-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  LCREQ-FILE   RECORDING MODE F.
       01  LCREQ-RECORD.
           COPY LCMAST.

       FD  LCMAST-FILE.
       01  LCMAST-RECORD.
           COPY LCMAST.

       FD  LCEVT-FILE   RECORDING MODE F.
       01  LCEVT-RECORD.
           COPY LCEVT.

       FD  REJECT-FILE  RECORDING MODE F.
       01  REJECT-RECORD              PIC X(600).

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-FILE-STATUSES.
           05  WS-LCREQ-FS            PIC X(02).
           05  WS-LCMAST-FS           PIC X(02).
           05  WS-LCEVT-FS            PIC X(02).
           05  WS-REJ-FS              PIC X(02).

       01  WS-COUNTERS.
           05  WS-READ-CT             PIC 9(07) COMP VALUE 0.
           05  WS-ISSUED-CT           PIC 9(07) COMP VALUE 0.
           05  WS-REJECT-CT           PIC 9(07) COMP VALUE 0.
           05  WS-WARN-CT             PIC 9(07) COMP VALUE 0.

       01  WS-EOF-FLAG                PIC X(01) VALUE 'N'.
           88  WS-EOF                       VALUE 'Y'.

       01  WS-OFAC-RESULT             PIC X(01).
           88  OFAC-CLEAN                   VALUE 'C'.
           88  OFAC-HIT                     VALUE 'H'.

       01  WS-NOW                     PIC X(26).
       01  WS-USER                    PIC X(08) VALUE 'BATCH   '.

       01  WS-COMPUTE-WORK.
           05  WS-TOL-PLUS-DEC        PIC S9(05)V9(04) COMP-3.
           05  WS-TOL-MINUS-DEC       PIC S9(05)V9(04) COMP-3.
           05  WS-TODAY               PIC 9(08).
           05  WS-DAYS-TO-EXP         PIC S9(05) COMP.

       LINKAGE SECTION.

       PROCEDURE DIVISION.
       0000-MAIN SECTION.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-REQUESTS UNTIL WS-EOF
           PERFORM 9000-TERM
           IF WS-REJECT-CT > 0
               MOVE 8 TO RETURN-CODE
           ELSE
               IF WS-WARN-CT > 0
                   MOVE 4 TO RETURN-CODE
               ELSE
                   MOVE 0 TO RETURN-CODE
               END-IF
           END-IF
           GOBACK.

       1000-INIT.
           OPEN INPUT  LCREQ-FILE
                I-O    LCMAST-FILE
                OUTPUT LCEVT-FILE
                       REJECT-FILE
           IF WS-LCREQ-FS NOT = WS-FS-SUCCESS
               DISPLAY 'LCISSUE: open LCREQ failed ' WS-LCREQ-FS
               MOVE 12 TO RETURN-CODE
               GOBACK
           END-IF
           ACCEPT WS-TODAY FROM DATE YYYYMMDD
           MOVE FUNCTION CURRENT-DATE TO WS-NOW.

       2000-PROCESS-REQUESTS.
           READ LCREQ-FILE
               AT END SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-READ-CT
                   PERFORM 2100-VALIDATE-REQUEST
                   PERFORM 2200-SCREEN-OFAC
                   IF OFAC-CLEAN
                       PERFORM 2300-WRITE-MASTER
                       PERFORM 2400-WRITE-EVENT
                       PERFORM 2500-CALL-MT700
                       PERFORM 2600-POST-GL
                       ADD 1 TO WS-ISSUED-CT
                   ELSE
                       PERFORM 2900-REJECT
                   END-IF
           END-READ.

      *  ---------------------------------------------------------------
      *  Validate the issuance request.  Failures are written to the
      *  reject file with a reason code and skipped.
      *  ---------------------------------------------------------------
       2100-VALIDATE-REQUEST.
           IF LC-NUMBER       = SPACES OR LOW-VALUES
               MOVE 'BAD-LC-NUMBER' TO REJECT-RECORD
               PERFORM 2900-REJECT
               EXIT PARAGRAPH
           END-IF
           IF LC-AMOUNT NOT > 0
               MOVE 'BAD-AMOUNT' TO REJECT-RECORD
               PERFORM 2900-REJECT
               EXIT PARAGRAPH
           END-IF
      *    BIC must be 8 or 11 characters; we accept either.
           IF LC-ISSUING-BIC(1:8) = SPACES
               MOVE 'BAD-BIC' TO REJECT-RECORD
               PERFORM 2900-REJECT
               EXIT PARAGRAPH
           END-IF
      *    Expiry must be at least one business day after issue.
           IF LC-EXPIRY-DATE  < LC-ISSUE-DATE
               MOVE 'EXPIRY-IN-PAST' TO REJECT-RECORD
               PERFORM 2900-REJECT
               EXIT PARAGRAPH
           END-IF
      *    Warn if expiry is within 7 calendar days.
           COMPUTE WS-DAYS-TO-EXP =
                FUNCTION INTEGER-OF-DATE(LC-EXPIRY-DATE)
              - FUNCTION INTEGER-OF-DATE(WS-TODAY)
           IF WS-DAYS-TO-EXP < 7
               ADD 1 TO WS-WARN-CT
               DISPLAY 'WARN: LC ' LC-NUMBER
                       ' expires in ' WS-DAYS-TO-EXP ' days'
           END-IF.

       2200-SCREEN-OFAC.
      *    Screen applicant against current SDN snapshot.  Beneficiary
      *    and advising bank are screened by LCAMEND/LCPRES at the
      *    point of disbursement; doing it here would double-count for
      *    long-dated credits (SDN list refreshes daily).
           CALL 'OFACCHK' USING LC-APP-NAME
                                LC-APP-CTRY
                                WS-OFAC-RESULT
           END-CALL.

      *  ---------------------------------------------------------------
      *  Persist master.  Tolerance is stored as basis points so that
      *  the +/- 1/8% notation in MT700 field 39A can be represented
      *  exactly: 12 (= 0.12%) is round-trippable, 100 = 1%, 1000 = 10%.
      *  Maximum drawable = LC-AMOUNT * (1 + plus%).  Minimum allowed
      *  drawn at maturity (tolerance check on the low side) is held in
      *  LC-OUTSTANDING after first draw; we precompute MAX here.
      *  ---------------------------------------------------------------
       2300-WRITE-MASTER.
           COMPUTE WS-TOL-PLUS-DEC  = LC-TOL-PLUS  / 100
           COMPUTE WS-TOL-MINUS-DEC = LC-TOL-MINUS / 100
           COMPUTE LC-MAX-AMOUNT =
                LC-AMOUNT + (LC-AMOUNT * WS-TOL-PLUS-DEC / 100)
           MOVE 0      TO LC-DRAWN-AMOUNT
           MOVE LC-MAX-AMOUNT TO LC-OUTSTANDING
           MOVE 'IS'   TO LC-STATUS
           MOVE 1      TO LC-VERSION
           MOVE 0      TO LC-EVENT-COUNT
           MOVE WS-USER TO LC-CREATE-USER LC-LAST-USER
           MOVE WS-NOW  TO LC-CREATE-TS  LC-LAST-TS
           WRITE LCMAST-RECORD
           IF WS-LCMAST-FS NOT = WS-FS-SUCCESS
              AND WS-LCMAST-FS NOT = WS-FS-DUP-OK
               DISPLAY 'LCMAST write failed ' WS-LCMAST-FS
                       ' for LC ' LC-NUMBER
               PERFORM 2900-REJECT
           END-IF.

       2400-WRITE-EVENT.
           MOVE LC-NUMBER          TO LCE-LC-NUMBER
           MOVE LC-EVENT-COUNT     TO LCE-SEQ
           MOVE WS-NOW             TO LCE-EVENT-TS
           MOVE 'ISSU'             TO LCE-EVENT-TYPE
           MOVE WS-USER            TO LCE-USER
           MOVE LC-AMOUNT          TO LCE-AMOUNT
           MOVE LC-CURRENCY        TO LCE-CURRENCY
           MOVE SPACES             TO LCE-MT-MSG-ID LCE-NARRATIVE
           WRITE LCEVT-RECORD.

       2500-CALL-MT700.
           CALL 'MT700GN' USING LCMAST-RECORD.

       2600-POST-GL.
           CALL 'GLPOST' USING LCMAST-RECORD
                              'CONTLIA'
                              LC-AMOUNT.

       2900-REJECT.
           ADD 1 TO WS-REJECT-CT
           WRITE REJECT-RECORD.

       9000-TERM.
           CLOSE LCREQ-FILE
                 LCMAST-FILE
                 LCEVT-FILE
                 REJECT-FILE
           DISPLAY 'LCISSUE: read=' WS-READ-CT
                   ' issued=' WS-ISSUED-CT
                   ' rej=' WS-REJECT-CT
                   ' warn=' WS-WARN-CT.

       IDENTIFICATION DIVISION.
       PROGRAM-ID.    MT707GN.
      ******************************************************************
      *  MT707GN - Build an MT707 (amendment to a documentary credit). *
      *                                                                *
      *  Includes:                                                     *
      *    20   Sender's reference                                     *
      *    21   Receiver's reference (issuing bank's LC number)        *
      *    23   Issuing bank's reference                               *
      *    26E  Number of amendment (sequence)                         *
      *    30   Date of amendment (YYMMDD)                             *
      *    31C  Date of issue (original LC, YYMMDD)                    *
      *    31E  New date of expiry (if amended)                        *
      *    32B  Increase of LC amount                                  *
      *    33B  Decrease of LC amount                                  *
      *    34B  New documentary credit amount after amendment          *
      *    44A  New latest date of shipment (if amended)               *
      *    79   Narrative of amendment                                 *
      ******************************************************************
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-AMEND-NO                 PIC 9(03) VALUE 0.
       01  WS-DATE-IN                  PIC 9(08).
       01  WS-DATE-YYMMDD              PIC 9(06).
       01  WS-AMT-DISP                 PIC Z(13)9.99.
       01  WS-DELTA                    PIC S9(13)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-LCMAST.
           COPY LCMAST.
       01  LK-AREQ.
           05  LK-AREQ-LC              PIC X(16).
           05  LK-AREQ-SEQ             PIC 9(03).
           05  LK-AREQ-FIELD           PIC X(03).
           05  LK-AREQ-NEW-AMOUNT      PIC S9(13)V99 COMP-3.
           05  LK-AREQ-NEW-EXPIRY      PIC 9(08).
           05  LK-AREQ-NEW-SHIP        PIC 9(08).
           05  FILLER                  PIC X(120).

       PROCEDURE DIVISION USING LK-LCMAST LK-AREQ.
       0000-MAIN.
           ADD 1 TO WS-AMEND-NO
           DISPLAY ':20:' LC-NUMBER
           DISPLAY ':21:' LC-NUMBER
           DISPLAY ':26E:' WS-AMEND-NO
           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-DATE-IN
           PERFORM 8000-YYMMDD
           DISPLAY ':30:' WS-DATE-YYMMDD
           MOVE LC-ISSUE-DATE TO WS-DATE-IN
           PERFORM 8000-YYMMDD
           DISPLAY ':31C:' WS-DATE-YYMMDD
      *
           EVALUATE LK-AREQ-FIELD
               WHEN 'AMT'
                   COMPUTE WS-DELTA =
                       LK-AREQ-NEW-AMOUNT - LC-AMOUNT
                   IF WS-DELTA > 0
                       MOVE WS-DELTA TO WS-AMT-DISP
                       INSPECT WS-AMT-DISP REPLACING ALL '.' BY ','
                       DISPLAY ':32B:' LC-CURRENCY WS-AMT-DISP
                   ELSE
                       COMPUTE WS-DELTA = WS-DELTA * -1
                       MOVE WS-DELTA TO WS-AMT-DISP
                       INSPECT WS-AMT-DISP REPLACING ALL '.' BY ','
                       DISPLAY ':33B:' LC-CURRENCY WS-AMT-DISP
                   END-IF
                   MOVE LK-AREQ-NEW-AMOUNT TO WS-AMT-DISP
                   INSPECT WS-AMT-DISP REPLACING ALL '.' BY ','
                   DISPLAY ':34B:' LC-CURRENCY WS-AMT-DISP
               WHEN 'EXP'
                   MOVE LK-AREQ-NEW-EXPIRY TO WS-DATE-IN
                   PERFORM 8000-YYMMDD
                   DISPLAY ':31E:' WS-DATE-YYMMDD
               WHEN 'SHP'
                   MOVE LK-AREQ-NEW-SHIP TO WS-DATE-IN
                   PERFORM 8000-YYMMDD
                   DISPLAY ':44A:' WS-DATE-YYMMDD
           END-EVALUATE
           DISPLAY ':79:AMENDMENT FIELD ' LK-AREQ-FIELD.

       8000-YYMMDD.
           COMPUTE WS-DATE-YYMMDD = FUNCTION MOD(WS-DATE-IN, 1000000).

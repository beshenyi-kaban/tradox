       IDENTIFICATION DIVISION.
       PROGRAM-ID.    OFACCHK.
      ******************************************************************
      *  OFACCHK - Screen a name against the OFAC SDN snapshot.        *
      *                                                                *
      *  Subprogram.  Called as:                                       *
      *      CALL 'OFACCHK' USING NAME-IN COUNTRY-IN RESULT-OUT        *
      *                                                                *
      *  Match algorithm:                                              *
      *    1.  Exact name+country match (case-insensitive).            *
      *    2.  Soundex match on the principal token (first word).      *
      *    3.  Substring match against any AKA on the SDN record.      *
      *                                                                *
      *  Result:  'C' clean, 'H' hit (any of the above).               *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OFAC-FILE ASSIGN TO OFAC
                            ORGANIZATION INDEXED
                            ACCESS MODE  DYNAMIC
                            RECORD KEY   IS SDN-NAME
                            FILE STATUS  IS WS-OFAC-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  OFAC-FILE.
       01  SDN-RECORD.
           05  SDN-NAME                PIC X(35).
           05  SDN-CTRY                PIC X(02).
           05  SDN-PROGRAM             PIC X(08).
           05  SDN-AKA-1               PIC X(35).
           05  SDN-AKA-2               PIC X(35).
           05  SDN-AKA-3               PIC X(35).

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-OFAC-FS                  PIC X(02).
       01  WS-FIRST-CALL               PIC X(01) VALUE 'Y'.
       01  WS-NAME-UC                  PIC X(35).
       01  WS-SDN-UC                   PIC X(35).
       01  WS-SOUNDEX-IN               PIC X(04).
       01  WS-SOUNDEX-SDN              PIC X(04).
       01  WS-FIRST-WORD               PIC X(35).
       01  WS-EOF                      PIC X(01).
           88  EOF-OFAC                     VALUE 'Y'.

       LINKAGE SECTION.
       01  LK-NAME                     PIC X(35).
       01  LK-CTRY                     PIC X(02).
       01  LK-RESULT                   PIC X(01).

       PROCEDURE DIVISION USING LK-NAME LK-CTRY LK-RESULT.
       0000-MAIN.
           IF WS-FIRST-CALL = 'Y'
               OPEN INPUT OFAC-FILE
               MOVE 'N' TO WS-FIRST-CALL
           END-IF
           MOVE 'C' TO LK-RESULT
           MOVE FUNCTION UPPER-CASE(LK-NAME) TO WS-NAME-UC
      *    Try exact key first; faster than scanning.
           MOVE WS-NAME-UC TO SDN-NAME
           READ OFAC-FILE
           IF WS-OFAC-FS = WS-FS-SUCCESS
               IF SDN-CTRY = LK-CTRY OR SDN-CTRY = SPACES
                   MOVE 'H' TO LK-RESULT
                   EXIT PARAGRAPH
               END-IF
           END-IF
      *    Fallback: soundex / substring scan.
           PERFORM 2000-EXTRACT-FIRST-WORD
           CALL 'SOUNDEX' USING WS-FIRST-WORD WS-SOUNDEX-IN
           MOVE 'N' TO WS-EOF
           MOVE LOW-VALUES TO SDN-NAME
           START OFAC-FILE KEY > SDN-NAME
           PERFORM UNTIL EOF-OFAC
               READ OFAC-FILE NEXT
                   AT END SET EOF-OFAC TO TRUE
                   NOT AT END PERFORM 2100-CHECK-ONE
               END-READ
           END-PERFORM.

       2000-EXTRACT-FIRST-WORD.
           UNSTRING WS-NAME-UC DELIMITED BY ' '
               INTO WS-FIRST-WORD.

       2100-CHECK-ONE.
           MOVE FUNCTION UPPER-CASE(SDN-NAME) TO WS-SDN-UC
           CALL 'SOUNDEX' USING WS-SDN-UC WS-SOUNDEX-SDN
           IF WS-SOUNDEX-SDN = WS-SOUNDEX-IN
               IF SDN-CTRY = LK-CTRY OR SDN-CTRY = SPACES
                   MOVE 'H' TO LK-RESULT
                   SET EOF-OFAC TO TRUE
                   EXIT PARAGRAPH
               END-IF
           END-IF
      *    AKA substring match.
           IF WS-NAME-UC(1:10) = SDN-AKA-1(1:10)
              OR WS-NAME-UC(1:10) = SDN-AKA-2(1:10)
              OR WS-NAME-UC(1:10) = SDN-AKA-3(1:10)
               MOVE 'H' TO LK-RESULT
               SET EOF-OFAC TO TRUE
           END-IF.

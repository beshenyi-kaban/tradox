       IDENTIFICATION DIVISION.
       PROGRAM-ID.    SOUNDEX.
      ******************************************************************
      *  SOUNDEX - Knuth-style Soundex code (1 letter + 3 digits).     *
      *                                                                *
      *  Step 1.  Keep first letter.                                   *
      *  Step 2.  Replace letters by digits:                           *
      *           B,F,P,V                  -> 1                        *
      *           C,G,J,K,Q,S,X,Z          -> 2                        *
      *           D,T                      -> 3                        *
      *           L                        -> 4                        *
      *           M,N                      -> 5                        *
      *           R                        -> 6                        *
      *           A,E,I,O,U,H,W,Y          -> drop                     *
      *  Step 3.  Collapse adjacent duplicate digits.                  *
      *  Step 4.  Pad with zeros / truncate to 4 chars.                *
      ******************************************************************
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-IN-UC                    PIC X(35).
       01  WS-OUT                      PIC X(04).
       01  WS-I                        PIC 9(02) COMP.
       01  WS-J                        PIC 9(02) COMP VALUE 0.
       01  WS-CH                       PIC X(01).
       01  WS-CODE                     PIC X(01).
       01  WS-LAST                     PIC X(01).

       LINKAGE SECTION.
       01  LK-NAME                     PIC X(35).
       01  LK-CODE                     PIC X(04).

       PROCEDURE DIVISION USING LK-NAME LK-CODE.
       0000-MAIN.
           MOVE FUNCTION UPPER-CASE(LK-NAME) TO WS-IN-UC
           MOVE '0000' TO WS-OUT
           MOVE WS-IN-UC(1:1) TO WS-OUT(1:1)
           MOVE 1 TO WS-J
           MOVE SPACES TO WS-LAST
           PERFORM VARYING WS-I FROM 2 BY 1 UNTIL WS-I > 35
               MOVE WS-IN-UC(WS-I:1) TO WS-CH
               PERFORM 1000-MAP
               IF WS-CODE NOT = SPACE AND WS-CODE NOT = WS-LAST
                   ADD 1 TO WS-J
                   IF WS-J <= 4
                       MOVE WS-CODE TO WS-OUT(WS-J:1)
                   END-IF
                   MOVE WS-CODE TO WS-LAST
               END-IF
           END-PERFORM
           MOVE WS-OUT TO LK-CODE.

       1000-MAP.
           EVALUATE WS-CH
               WHEN 'B' WHEN 'F' WHEN 'P' WHEN 'V'
                   MOVE '1' TO WS-CODE
               WHEN 'C' WHEN 'G' WHEN 'J' WHEN 'K'
               WHEN 'Q' WHEN 'S' WHEN 'X' WHEN 'Z'
                   MOVE '2' TO WS-CODE
               WHEN 'D' WHEN 'T'
                   MOVE '3' TO WS-CODE
               WHEN 'L'
                   MOVE '4' TO WS-CODE
               WHEN 'M' WHEN 'N'
                   MOVE '5' TO WS-CODE
               WHEN 'R'
                   MOVE '6' TO WS-CODE
               WHEN OTHER
                   MOVE SPACE TO WS-CODE
           END-EVALUATE.

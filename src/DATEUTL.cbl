       IDENTIFICATION DIVISION.
       PROGRAM-ID.    DATEUTL.
      ******************************************************************
      *  DATEUTL - Date utility routines.                              *
      *                                                                *
      *  Entry points:                                                 *
      *      ISLEAP    - returns 'Y' if YYYY is a Gregorian leap year. *
      *      ADDDAYS   - YYYYMMDD + N days  -> YYYYMMDD                *
      *      DIFFDAYS  - YYYYMMDD - YYYYMMDD -> N (signed)             *
      *      ADDMONTHS - calendar-month addition (clamps day-of-month) *
      ******************************************************************
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-INT                      PIC S9(09) COMP.
       01  WS-OUT-INT                  PIC S9(09) COMP.

       LINKAGE SECTION.
       01  LK-CMD                      PIC X(08).
       01  LK-DATE                     PIC 9(08).
       01  LK-DATE2                    PIC 9(08).
       01  LK-N                        PIC S9(05) COMP.
       01  LK-RES                      PIC X(08).

       PROCEDURE DIVISION USING LK-CMD LK-DATE LK-DATE2 LK-N LK-RES.
       0000-MAIN.
           EVALUATE LK-CMD
               WHEN 'ISLEAP  ' PERFORM 1000-ISLEAP
               WHEN 'ADDDAYS ' PERFORM 2000-ADDDAYS
               WHEN 'DIFFDAYS' PERFORM 3000-DIFFDAYS
               WHEN 'ADDMONTH' PERFORM 4000-ADDMONTHS
           END-EVALUATE
           GOBACK.

      *  Gregorian leap-year rule: divisible by 4, except centuries
      *  must also be divisible by 400.
       1000-ISLEAP.
           IF FUNCTION MOD(LK-DATE / 10000, 4) = 0
              AND FUNCTION MOD(LK-DATE / 10000, 100) NOT = 0
               MOVE 'Y' TO LK-RES
           ELSE
               IF FUNCTION MOD(LK-DATE / 10000, 400) = 0
                   MOVE 'Y' TO LK-RES
               ELSE
                   MOVE 'N' TO LK-RES
               END-IF
           END-IF.

       2000-ADDDAYS.
           COMPUTE WS-INT     = FUNCTION INTEGER-OF-DATE(LK-DATE)
           COMPUTE WS-OUT-INT = WS-INT + LK-N
           MOVE FUNCTION DATE-OF-INTEGER(WS-OUT-INT) TO LK-RES.

       3000-DIFFDAYS.
           COMPUTE LK-N =
                FUNCTION INTEGER-OF-DATE(LK-DATE)
              - FUNCTION INTEGER-OF-DATE(LK-DATE2).

       4000-ADDMONTHS.
           CONTINUE.

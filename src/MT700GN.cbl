       IDENTIFICATION DIVISION.
       PROGRAM-ID.    MT700GN.
      ******************************************************************
      *  MT700GN - Build an MT700 (issue of a documentary credit) and  *
      *           append it to MTOUT.                                  *
      *                                                                *
      *  Mandatory fields produced:                                    *
      *    27   Sequence of total                                      *
      *    40A  Form of documentary credit                             *
      *    20   Sender's reference (= LC-NUMBER)                       *
      *    31C  Date of issue (YYMMDD)                                 *
      *    40E  Applicable rules ('UCP LATEST VERSION')                *
      *    31D  Date and place of expiry (YYMMDD <place>)              *
      *    50   Applicant                                              *
      *    59   Beneficiary                                            *
      *    32B  Currency code, amount                                  *
      *    39A  Percentage credit amount tolerance                     *
      *    41A  Available with / by                                    *
      *    42C  Drafts at...                                           *
      *    43P  Partial shipments                                      *
      *    43T  Transhipment                                           *
      *    44E  Port of loading                                        *
      *    44F  Port of discharge                                      *
      *    44C  Latest date of shipment (YYMMDD)                       *
      *    45A  Description of goods                                   *
      *    46A  Documents required (free text from product table)      *
      *    47A  Additional conditions (free text)                      *
      *    71D  Charges                                                *
      *    49   Confirmation instructions                              *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MTOUT-FILE ASSIGN TO MTOUT
                             ORGANIZATION SEQUENTIAL
                             FILE STATUS  IS WS-MT-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  MTOUT-FILE   RECORDING MODE V.
       01  MTOUT-REC                   PIC X(10000).

       WORKING-STORAGE SECTION.
       COPY FILESTAT.
       01  WS-MT-FS                    PIC X(02).
       01  WS-FIRST                    PIC X(01) VALUE 'Y'.
       01  WS-BUF                      PIC X(10000).
       01  WS-LEN                      PIC 9(05) COMP VALUE 0.
       01  WS-AMT-DISP                 PIC Z(13)9.99.
       01  WS-AMT-RAW                  PIC X(17).
       01  WS-CCY-UC                   PIC X(03).
       01  WS-DATE-YYMMDD              PIC 9(06).
       01  WS-DATE-IN                  PIC 9(08).
       01  WS-TOL-DISP                 PIC Z9.

       LINKAGE SECTION.
       01  LK-LCMAST.
           COPY LCMAST.

       PROCEDURE DIVISION USING LK-LCMAST.
       0000-MAIN.
           IF WS-FIRST = 'Y'
               OPEN EXTEND MTOUT-FILE
               MOVE 'N' TO WS-FIRST
           END-IF
           MOVE SPACES TO WS-BUF
           MOVE 0      TO WS-LEN
           PERFORM 1000-WRITE-HEADER
           PERFORM 1100-FIELD-27
           PERFORM 1200-FIELD-40A
           PERFORM 1300-FIELD-20
           PERFORM 1400-FIELD-31C
           PERFORM 1500-FIELD-40E
           PERFORM 1600-FIELD-31D
           PERFORM 1700-FIELD-50
           PERFORM 1800-FIELD-59
           PERFORM 1900-FIELD-32B
           PERFORM 2000-FIELD-39A
           PERFORM 2100-FIELD-41A
           PERFORM 2200-FIELD-43P
           PERFORM 2300-FIELD-43T
           PERFORM 2400-FIELD-44C
           PERFORM 2500-FIELD-45A
           PERFORM 2600-FIELD-71D
           PERFORM 2700-FIELD-49
           PERFORM 9000-EMIT.

       1000-WRITE-HEADER.
           STRING '{1:F01' LC-ISSUING-BIC '0000000000}'
                  '{2:I700' LC-ADVISING-BIC 'N}'
                  '{4:'
               DELIMITED BY SIZE
               INTO WS-BUF
               POINTER WS-LEN.

       1100-FIELD-27.
           STRING ':27:1/1' X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1200-FIELD-40A.
           STRING ':40A:IRREVOCABLE' X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1300-FIELD-20.
           STRING ':20:' LC-NUMBER X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1400-FIELD-31C.
           MOVE LC-ISSUE-DATE TO WS-DATE-IN
           PERFORM 8000-FMT-YYMMDD
           STRING ':31C:' WS-DATE-YYMMDD X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1500-FIELD-40E.
           STRING ':40E:UCP LATEST VERSION' X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1600-FIELD-31D.
           MOVE LC-EXPIRY-DATE TO WS-DATE-IN
           PERFORM 8000-FMT-YYMMDD
           STRING ':31D:' WS-DATE-YYMMDD LC-EXPIRY-PLACE
                  X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1700-FIELD-50.
           STRING ':50:' LC-APP-NAME X'15'
                         LC-APP-ADDR-1 X'15'
                         LC-APP-ADDR-2 X'15'
               DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       1800-FIELD-59.
           STRING ':59:' LC-BEN-NAME X'15'
                         LC-BEN-ADDR-1 X'15'
                         LC-BEN-ADDR-2 X'15'
               DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

      *  Field 32B: 3-char ISO currency code + amount with comma as
      *  decimal separator.  Trailing decimals required by SWIFT even
      *  for zero-decimal currencies (JPY, KRW, ...).
       1900-FIELD-32B.
           MOVE FUNCTION UPPER-CASE(LC-CURRENCY(1:2)) TO WS-CCY-UC(1:2)
           MOVE LC-CURRENCY(3:1)                      TO WS-CCY-UC(3:1)
           MOVE LC-AMOUNT TO WS-AMT-DISP
           INSPECT WS-AMT-DISP REPLACING ALL '.' BY ','
           STRING ':32B:' WS-CCY-UC WS-AMT-DISP
                  X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2000-FIELD-39A.
           COMPUTE WS-TOL-DISP = LC-TOL-PLUS / 100
           STRING ':39A:' WS-TOL-DISP '/' WS-TOL-DISP
                  X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2100-FIELD-41A.
           STRING ':41A:' LC-NEGO-BIC ' BY NEGOTIATION'
                  X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2200-FIELD-43P.
           IF LC-PARTIAL-ALLOWED
               STRING ':43P:ALLOWED' X'15' DELIMITED BY SIZE
                   INTO WS-BUF POINTER WS-LEN
           ELSE
               STRING ':43P:NOT ALLOWED' X'15' DELIMITED BY SIZE
                   INTO WS-BUF POINTER WS-LEN
           END-IF.

       2300-FIELD-43T.
           STRING ':43T:' LC-TRANSHIP X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2400-FIELD-44C.
           MOVE LC-LATEST-SHIP-DATE TO WS-DATE-IN
           PERFORM 8000-FMT-YYMMDD
           STRING ':44C:' WS-DATE-YYMMDD X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2500-FIELD-45A.
           STRING ':45A:' LC-GOODS-DESC X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2600-FIELD-71D.
           STRING ':71D:CHARGES ' LC-CHARGES-PARTY
                  X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

       2700-FIELD-49.
           STRING ':49:WITHOUT' X'15' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN.

      *  YYYYMMDD -> YYMMDD as expected by SWIFT category-7 messages.
       8000-FMT-YYMMDD.
           COMPUTE WS-DATE-YYMMDD = FUNCTION MOD(WS-DATE-IN, 1000000).

       9000-EMIT.
           STRING '-}' DELIMITED BY SIZE
               INTO WS-BUF POINTER WS-LEN
           MOVE WS-BUF TO MTOUT-REC
           WRITE MTOUT-REC.

       IDENTIFICATION DIVISION.
       PROGRAM-ID.    MT754PR.
      ******************************************************************
      *  MT754PR - Build MT754 (Advice of Payment / Acceptance /       *
      *           Negotiation) sent by issuing bank to negotiating /   *
      *           reimbursing bank.                                    *
      *                                                                *
      *  Important fields:                                             *
      *    20   Sender's reference                                     *
      *    21   Reference of credit                                    *
      *    32B  Principal amount paid                                  *
      *    33B  Total amount claimed (principal + charges)             *
      *    71B  Charges (deducted from claim or added to it)           *
      *    73   Charges added (as opposed to deducted)                 *
      *    34B  Net amount remitted                                    *
      *                                                                *
      *  Charges are added to the claim when the applicant bears them  *
      *  (LC-CHARGES-OUR), deducted otherwise.                         *
      ******************************************************************
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-DISP                     PIC Z(13)9.99.
       01  WS-TOTAL                    PIC S9(13)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-LCMAST.
           COPY LCMAST.
       01  LK-NET                      PIC S9(13)V99 COMP-3.
       01  LK-CHARGES                  PIC S9(11)V99 COMP-3.

       PROCEDURE DIVISION USING LK-LCMAST LK-NET LK-CHARGES.
       0000-MAIN.
           DISPLAY ':20:PMT' LC-NUMBER(1:13)
           DISPLAY ':21:' LC-NUMBER
           MOVE LK-NET TO WS-DISP
           INSPECT WS-DISP REPLACING ALL '.' BY ','
           DISPLAY ':32B:' LC-CURRENCY WS-DISP
      *
           IF LC-CHARGES-OUR
               COMPUTE WS-TOTAL = LK-NET - LK-CHARGES
           ELSE
               COMPUTE WS-TOTAL = LK-NET + LK-CHARGES
           END-IF
           MOVE WS-TOTAL TO WS-DISP
           INSPECT WS-DISP REPLACING ALL '.' BY ','
           DISPLAY ':33B:' LC-CURRENCY WS-DISP
           MOVE LK-CHARGES TO WS-DISP
           INSPECT WS-DISP REPLACING ALL '.' BY ','
           DISPLAY ':71B:' LC-CURRENCY WS-DISP
           DISPLAY ':34B:' LC-CURRENCY WS-DISP.

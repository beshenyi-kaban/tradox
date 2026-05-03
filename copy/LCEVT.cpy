      ******************************************************************
      *  LCEVT - LC event log entry (ESDS, append-only)                *
      ******************************************************************
       01  LCE-EVENT-RECORD.
           05  LCE-LC-NUMBER           PIC X(16).
           05  LCE-SEQ                 PIC 9(05) COMP.
           05  LCE-EVENT-TS            PIC X(26).
           05  LCE-EVENT-TYPE          PIC X(04).
               88  LCE-EV-ISSUE             VALUE 'ISSU'.
               88  LCE-EV-AMEND             VALUE 'AMND'.
               88  LCE-EV-PRES              VALUE 'PRES'.
               88  LCE-EV-DRAW              VALUE 'DRAW'.
               88  LCE-EV-DISC              VALUE 'DISC'.
               88  LCE-EV-WAIV              VALUE 'WAIV'.
               88  LCE-EV-REFUSE            VALUE 'REFU'.
               88  LCE-EV-PAY               VALUE 'PAYM'.
               88  LCE-EV-EXPIR             VALUE 'EXPI'.
               88  LCE-EV-CANCEL            VALUE 'CNCL'.
               88  LCE-EV-FEE               VALUE 'FEE '.
           05  LCE-USER                PIC X(08).
           05  LCE-AMOUNT              PIC S9(13)V99 COMP-3.
           05  LCE-CURRENCY            PIC X(03).
           05  LCE-MT-MSG-ID           PIC X(16).
           05  LCE-NARRATIVE           PIC X(120).

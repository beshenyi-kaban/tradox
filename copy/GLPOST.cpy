      ******************************************************************
      *  GLPOST - General-ledger journal posting record (QSAM out)     *
      *                                                                *
      *  Each LC event produces one or more journal lines.  The poster *
      *  groups lines into a balanced batch (sum of DR = sum of CR)    *
      *  before they are accepted by the GL engine.                    *
      ******************************************************************
       01  GL-POST-RECORD.
           05  GL-BATCH-ID             PIC X(12).
           05  GL-JRNL-ID              PIC X(16).
           05  GL-LINE-NO              PIC 9(04).
           05  GL-COMPANY              PIC X(04).
           05  GL-ACCOUNT              PIC X(10).
           05  GL-COST-CENTRE          PIC X(06).
           05  GL-PRODUCT              PIC X(04).
           05  GL-DR-CR                PIC X(01).
               88  GL-DEBIT                  VALUE 'D'.
               88  GL-CREDIT                 VALUE 'C'.
           05  GL-AMOUNT               PIC S9(13)V99 COMP-3.
           05  GL-CURRENCY             PIC X(03).
           05  GL-FX-RATE              PIC S9(05)V9(08) COMP-3.
           05  GL-AMOUNT-BASE          PIC S9(13)V99 COMP-3.
           05  GL-VALUE-DATE           PIC 9(08).
           05  GL-EFFECTIVE-DATE       PIC 9(08).
           05  GL-LC-NUMBER            PIC X(16).
           05  GL-NARRATIVE            PIC X(60).
           05  GL-USER                 PIC X(08).
           05  GL-FILLER               PIC X(15).

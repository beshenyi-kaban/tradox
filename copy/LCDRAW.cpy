      ******************************************************************
      *  LCDRAW - Drawing / presentation record (KSDS)                 *
      *  Primary key: LC-NUMBER (16) + LCD-DRAW-SEQ (4) = 20 bytes     *
      *  One record per presentation; multiple presentations / draws   *
      *  per LC are supported (partial shipments, multiple invoices).  *
      ******************************************************************
       01  LCD-DRAW-RECORD.
           05  LCD-LC-NUMBER           PIC X(16).
           05  LCD-DRAW-SEQ            PIC 9(04).
           05  LCD-STATUS              PIC X(02).
               88  LCD-RECEIVED              VALUE 'RC'.
               88  LCD-EXAMINING             VALUE 'EX'.
               88  LCD-CONFORMING            VALUE 'CF'.
               88  LCD-DISCREPANT            VALUE 'DS'.
               88  LCD-WAIVED                VALUE 'WV'.
               88  LCD-REFUSED               VALUE 'RF'.
               88  LCD-PAID                  VALUE 'PD'.
               88  LCD-ACCEPTED              VALUE 'AC'.
      *
      *  Presentation.
           05  LCD-PRES-DATE           PIC 9(08).
           05  LCD-PRES-BY-BIC         PIC X(11).
           05  LCD-DOCS-BMP            PIC X(32).
      *
      *  Shipment data taken from B/L or transport doc.
           05  LCD-SHIP-DATE           PIC 9(08).
           05  LCD-BL-NUMBER           PIC X(20).
           05  LCD-INVOICE-NUMBER      PIC X(20).
           05  LCD-INVOICE-DATE        PIC 9(08).
      *
      *  Amount drawn.
           05  LCD-CURRENCY            PIC X(03).
           05  LCD-AMOUNT              PIC S9(13)V99 COMP-3.
           05  LCD-CHARGES             PIC S9(11)V99 COMP-3.
           05  LCD-NET-SETTLE          PIC S9(13)V99 COMP-3.
      *
      *  Settlement.
           05  LCD-VALUE-DATE          PIC 9(08).
           05  LCD-SETTLE-TYPE         PIC X(01).
               88  LCD-SET-SIGHT             VALUE 'S'.
               88  LCD-SET-DEFERRED          VALUE 'D'.
               88  LCD-SET-ACCEPT            VALUE 'A'.
           05  LCD-MATURITY-DATE       PIC 9(08).
      *
      *  Discrepancies (up to 10 codes per presentation).
           05  LCD-DISCREP-CT          PIC 9(02).
           05  LCD-DISCREP-TBL         OCCURS 10 TIMES.
               10  LCD-DISC-CODE       PIC X(04).
               10  LCD-DISC-TEXT       PIC X(60).
           05  LCD-WAIVER-FLAG         PIC X(01).
           05  LCD-WAIVER-USER         PIC X(08).
           05  LCD-WAIVER-TS           PIC X(26).
      *
      *  Audit.
           05  LCD-CREATE-USER         PIC X(08).
           05  LCD-CREATE-TS           PIC X(26).
           05  LCD-LAST-USER           PIC X(08).
           05  LCD-LAST-TS             PIC X(26).
           05  FILLER                  PIC X(40).

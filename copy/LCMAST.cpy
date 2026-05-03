      ******************************************************************
      *  LCMAST  -  Letter of Credit master record (KSDS)              *
      *                                                                *
      *  Key      :  LC-NUMBER (16 bytes, alphanumeric)                *
      *  Length   :  fixed, 512 bytes                                  *
      *                                                                *
      *  All monetary fields are PIC S9(13)V99 COMP-3 (8 bytes).       *
      *  Dates are stored as YYYYMMDD in PIC 9(08) DISPLAY.            *
      *  All percentages are stored as basis points (1 bp = 0.01%)     *
      *  in PIC S9(5) COMP-3.                                          *
      ******************************************************************
       01  LC-MASTER-RECORD.
           05  LC-NUMBER               PIC X(16).
           05  LC-VERSION              PIC 9(03).
           05  LC-STATUS               PIC X(02).
               88  LC-PENDING               VALUE 'PE'.
               88  LC-ISSUED                VALUE 'IS'.
               88  LC-AMENDED               VALUE 'AM'.
               88  LC-DRAWN                 VALUE 'DR'.
               88  LC-FULLY-DRAWN           VALUE 'FD'.
               88  LC-EXPIRED               VALUE 'EX'.
               88  LC-CANCELLED             VALUE 'CA'.
           05  LC-FORM                 PIC X(02).
               88  LC-IRREVOCABLE           VALUE 'IR'.
               88  LC-IRREV-TRANSFER        VALUE 'IT'.
               88  LC-IRREV-CONFIRMED       VALUE 'IC'.
           05  LC-AVAIL-WITH           PIC X(02).
               88  LC-BY-PAYMENT            VALUE 'BP'.
               88  LC-BY-DEF-PAYMENT        VALUE 'BD'.
               88  LC-BY-ACCEPTANCE         VALUE 'BA'.
               88  LC-BY-NEGOTIATION        VALUE 'BN'.
      *
      *  Parties.  BIC is 8 or 11 chars; right-pad with spaces.
           05  LC-APPLICANT.
               10  LC-APP-NAME         PIC X(35).
               10  LC-APP-ADDR-1       PIC X(35).
               10  LC-APP-ADDR-2       PIC X(35).
               10  LC-APP-CTRY         PIC X(02).
           05  LC-BENEFICIARY.
               10  LC-BEN-NAME         PIC X(35).
               10  LC-BEN-ADDR-1       PIC X(35).
               10  LC-BEN-ADDR-2       PIC X(35).
               10  LC-BEN-CTRY         PIC X(02).
           05  LC-ISSUING-BIC          PIC X(11).
           05  LC-ADVISING-BIC         PIC X(11).
           05  LC-CONFIRMING-BIC       PIC X(11).
           05  LC-NEGO-BIC             PIC X(11).
      *
      *  Amount and tolerance.
      *  Tolerance is +/- in basis points; e.g. 1000 = 10%.
      *  LC-MAX-AMOUNT is precomputed at issue and updated on amendment.
           05  LC-CURRENCY             PIC X(03).
           05  LC-AMOUNT               PIC S9(13)V99 COMP-3.
           05  LC-TOL-PLUS             PIC S9(05)     COMP-3.
           05  LC-TOL-MINUS            PIC S9(05)     COMP-3.
           05  LC-MAX-AMOUNT           PIC S9(13)V99 COMP-3.
           05  LC-DRAWN-AMOUNT         PIC S9(13)V99 COMP-3.
           05  LC-OUTSTANDING          PIC S9(13)V99 COMP-3.
      *
      *  Dates.
           05  LC-ISSUE-DATE           PIC 9(08).
           05  LC-EXPIRY-DATE          PIC 9(08).
           05  LC-EXPIRY-PLACE         PIC X(29).
           05  LC-LATEST-SHIP-DATE     PIC 9(08).
           05  LC-PRES-PERIOD-DAYS     PIC 9(03).
      *
      *  Tenor (for deferred / acceptance).
           05  LC-TENOR-TYPE           PIC X(01).
               88  LC-TENOR-SIGHT           VALUE 'S'.
               88  LC-TENOR-DEFERRED        VALUE 'D'.
               88  LC-TENOR-ACCEPT          VALUE 'A'.
           05  LC-TENOR-DAYS           PIC 9(03).
           05  LC-TENOR-FROM           PIC X(02).
               88  LC-TENOR-FROM-BL         VALUE 'BL'.
               88  LC-TENOR-FROM-INV        VALUE 'IN'.
               88  LC-TENOR-FROM-NEG        VALUE 'NE'.
      *
      *  Shipment and goods.
           05  LC-PARTIAL-SHIP         PIC X(01).
               88  LC-PARTIAL-ALLOWED       VALUE 'Y'.
               88  LC-PARTIAL-PROHIBITED    VALUE 'N'.
           05  LC-TRANSHIP             PIC X(01).
           05  LC-PORT-LOAD            PIC X(35).
           05  LC-PORT-DISCH           PIC X(35).
           05  LC-INCOTERMS            PIC X(03).
           05  LC-GOODS-DESC           PIC X(70).
      *
      *  Charges and fees.
           05  LC-CHARGES-PARTY        PIC X(03).
               88  LC-CHARGES-OUR           VALUE 'OUR'.
               88  LC-CHARGES-BEN           VALUE 'BEN'.
               88  LC-CHARGES-SHA           VALUE 'SHA'.
           05  LC-ISSUE-COMM-BPS       PIC S9(05) COMP-3.
           05  LC-AMEND-FEE            PIC S9(09)V99 COMP-3.
           05  LC-NEGO-COMM-BPS        PIC S9(05) COMP-3.
           05  LC-COMMIT-FEE-BPS       PIC S9(05) COMP-3.
           05  LC-COMMIT-FEE-ACCR      PIC S9(13)V99 COMP-3.
      *
      *  Audit.
           05  LC-CREATE-USER          PIC X(08).
           05  LC-CREATE-TS            PIC X(26).
           05  LC-LAST-USER            PIC X(08).
           05  LC-LAST-TS              PIC X(26).
           05  LC-EVENT-COUNT          PIC 9(05) COMP.
           05  FILLER                  PIC X(20).

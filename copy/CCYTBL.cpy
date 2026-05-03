      ******************************************************************
      *  CCYTBL - Currency reference / FX rate table (KSDS)            *
      *  Key: CCY-CODE (3)                                             *
      *  Rate convention: CCY-RATE-USD is "units of CCY per 1 USD"     *
      *  except for USD itself where it is 1.00000000.                 *
      ******************************************************************
       01  CCY-RECORD.
           05  CCY-CODE                PIC X(03).
           05  CCY-NAME                PIC X(30).
           05  CCY-DECIMALS            PIC 9(01).
           05  CCY-RATE-USD            PIC S9(05)V9(08) COMP-3.
           05  CCY-RATE-DATE           PIC 9(08).
           05  CCY-COUNTRY             PIC X(02).
           05  CCY-ACTIVE              PIC X(01).
           05  FILLER                  PIC X(20).

      ******************************************************************
      *  MTMSG - SWIFT MT outbound message buffer.                     *
      *  Up to 10000 bytes; serialized to QSAM with one logical msg    *
      *  per record block (variable, RECFM=VB, LRECL=10004).           *
      ******************************************************************
       01  MT-MESSAGE.
           05  MT-HDR.
               10  MT-SENDER-BIC       PIC X(12).
               10  MT-RECEIVER-BIC     PIC X(12).
               10  MT-MSG-TYPE         PIC 9(03).
               10  MT-PRIORITY         PIC X(01).
               10  MT-MUR              PIC X(16).
               10  MT-TS               PIC X(26).
           05  MT-LEN                  PIC 9(05) COMP.
           05  MT-BODY                 PIC X(10000).

       01  MT-FIELD-AREA.
           05  MT-FLD-TAG              PIC X(03).
           05  MT-FLD-OPT              PIC X(01).
           05  MT-FLD-LEN              PIC 9(04) COMP.
           05  MT-FLD-VALUE            PIC X(500).

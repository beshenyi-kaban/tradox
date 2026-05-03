      ******************************************************************
      *  FILESTAT - common file status checking macros.                *
      ******************************************************************
       01  WS-FS-COMMON.
           05  WS-FS-SUCCESS           PIC X(02) VALUE '00'.
           05  WS-FS-DUP-OK            PIC X(02) VALUE '02'.
           05  WS-FS-EOF               PIC X(02) VALUE '10'.
           05  WS-FS-NOT-FOUND         PIC X(02) VALUE '23'.
           05  WS-FS-DUP-KEY           PIC X(02) VALUE '22'.
           05  WS-FS-RECORD-LOCKED     PIC X(02) VALUE '24'.

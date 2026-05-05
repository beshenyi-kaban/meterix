      ******************************************************************
      *  GLFEED - GENERAL LEDGER JOURNAL FEED                          *
      *  FB 256.  CR LINES = NEGATIVE GL-AMT, DR LINES = POSITIVE.     *
      ******************************************************************
       01  GLFEED-REC.
           05  GL-BATCH-ID             PIC X(10).
           05  GL-SEQ                  PIC 9(09).
           05  GL-POST-DT              PIC 9(08).
           05  GL-COMPANY              PIC X(04).
           05  GL-ACCOUNT              PIC X(10).
           05  GL-COSTCTR              PIC X(06).
           05  GL-AMT                  PIC S9(11)V99 COMP-3.
           05  GL-CURRENCY             PIC X(03).
           05  GL-DR-CR                PIC X(01).
           05  GL-DOC-TYPE             PIC X(02).
           05  GL-DOC-REF              PIC X(20).
           05  GL-NARRATIVE            PIC X(60).
           05  GL-FILLER               PIC X(120).

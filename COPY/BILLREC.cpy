      ******************************************************************
      *  BILLREC - BILL HEADER + LINES                                 *
      *  WRITTEN TO BILLHIST (RRDS).  ALSO USED IN-CORE BY MTRBILL.    *
      ******************************************************************
       01  BILL-HEADER.
           05  BH-ACCT-NO              PIC X(12).
           05  BH-BILL-NO              PIC 9(10).
           05  BH-CYCLE-RTE            PIC 9(03).
           05  BH-FROM-DT              PIC 9(08).
           05  BH-TO-DT                PIC 9(08).
           05  BH-DAYS                 PIC 9(03).
           05  BH-PREV-READ            PIC 9(07).
           05  BH-CURR-READ            PIC 9(07).
           05  BH-KWH-USED             PIC S9(7) COMP-3.
           05  BH-DUE-DT               PIC 9(08).
           05  BH-PRIOR-BAL            PIC S9(9)V99 COMP-3.
           05  BH-CURRENT-CHG          PIC S9(7)V99 COMP-3.
           05  BH-TAX-TOTAL            PIC S9(7)V99 COMP-3.
           05  BH-LATE-FEE             PIC S9(7)V99 COMP-3.
           05  BH-TOTAL-DUE            PIC S9(9)V99 COMP-3.
           05  BH-LINE-COUNT           PIC 9(02).

       01  BILL-LINE.
           05  BL-SEQ                  PIC 9(02).
           05  BL-CODE                 PIC X(04).
           05  BL-DESC                 PIC X(30).
           05  BL-QTY                  PIC S9(7)V9(3) COMP-3.
           05  BL-RATE                 PIC S9(2)V9(6) COMP-3.
           05  BL-AMT                  PIC S9(7)V99 COMP-3.
           05  BL-TAX-FLG              PIC X(01).

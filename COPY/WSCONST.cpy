      ******************************************************************
      *  WSCONST - SHARED WORKING-STORAGE CONSTANTS                    *
      ******************************************************************
       01  WS-CONST.
           05  WS-DAYS-PER-YR          PIC 9(03) VALUE 365.
           05  WS-LATE-PCT             PIC S9(1)V9(4) COMP-3 VALUE 0.0150.
           05  WS-DEPOSIT-INT-PCT      PIC S9(1)V9(4) COMP-3 VALUE 0.0200.
           05  WS-DEPOSIT-MIN-MONTHS   PIC 9(02) VALUE 12.
           05  WS-LIHEAP-INCOME-LIMIT  PIC 9(6) VALUE 060000.
      *    DAYS PAST DUE BEFORE LATE FEE APPLIES.
           05  WS-GRACE-DAYS           PIC 9(02) VALUE 25.
           05  WS-SHUTOFF-DAYS         PIC 9(03) VALUE 045.
      *    PUC FILED ROUNDING: HALF-EVEN ON FINAL TOTAL ONLY.
           05  WS-ROUND-MODE           PIC X(02) VALUE 'HE'.

       01  WS-FILE-STAT.
           05  WS-CUST-STAT            PIC X(02).
           05  WS-METR-STAT            PIC X(02).
           05  WS-RATE-STAT            PIC X(02).
           05  WS-READ-STAT            PIC X(02).
           05  WS-BILL-STAT            PIC X(02).
           05  WS-PMT-STAT             PIC X(02).
           05  WS-GL-STAT              PIC X(02).

       01  WS-COUNTERS.
           05  WS-READS-IN             PIC 9(09) VALUE ZERO.
           05  WS-BILLS-OUT            PIC 9(09) VALUE ZERO.
           05  WS-EXCEPTIONS           PIC 9(09) VALUE ZERO.
           05  WS-GROSS-REV            PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TAX-COLL             PIC S9(11)V99 COMP-3 VALUE ZERO.

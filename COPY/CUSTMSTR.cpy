      ******************************************************************
      *  CUSTMSTR  -  CUSTOMER / SERVICE AGREEMENT MASTER RECORD       *
      *               VSAM KSDS, KEY = CM-ACCT-NO                      *
      *               LRECL 480, FB                                    *
      *                                                                *
      *  ONE RECORD PER PREMISE-SERVICE.  A SINGLE CUSTOMER MAY HAVE   *
      *  MULTIPLE RECORDS (RESIDENCE + RENTAL, ETC).                   *
      ******************************************************************
       01  CUSTMSTR-REC.
           05  CM-ACCT-NO              PIC X(12).
           05  CM-PREMISE-ID           PIC X(10).
           05  CM-CUSTOMER-NAME        PIC X(40).
           05  CM-SVC-ADDR.
               10  CM-SVC-LINE1        PIC X(40).
               10  CM-SVC-LINE2        PIC X(40).
               10  CM-SVC-CITY         PIC X(25).
               10  CM-SVC-STATE        PIC X(02).
               10  CM-SVC-ZIP          PIC X(10).
           05  CM-RATE-CODE            PIC X(06).
           05  CM-METER-NO             PIC X(10).
           05  CM-CYCLE-RTE            PIC 9(03).
           05  CM-SVC-START-DT         PIC 9(08).
           05  CM-SVC-STOP-DT          PIC 9(08).
           05  CM-LAST-READ-DT         PIC 9(08).
           05  CM-LAST-READ-VAL        PIC 9(07).
           05  CM-LAST-BILL-DT         PIC 9(08).
      *    BALANCE-FWD IS UPDATED IN PLACE BY MTRPAY AND MTRBILL.
      *    SIGNED COMP-3, NEGATIVE = CREDIT BALANCE (CR ON STMT).
           05  CM-BALANCE-FWD          PIC S9(9)V99 COMP-3.
           05  CM-DEPOSIT-AMT          PIC S9(7)V99 COMP-3.
           05  CM-DEPOSIT-DT           PIC 9(08).
      *    BUDGET BILLING (LEVELIZED) PLAN STATUS:
      *      'A' ACTIVE  'P' PENDING  'T' TERMINATED  ' ' NOT ENROLLED
           05  CM-BUDGET-STATUS        PIC X(01).
           05  CM-BUDGET-AMT           PIC S9(5)V99 COMP-3.
           05  CM-BUDGET-DEFICIT       PIC S9(7)V99 COMP-3.
      *    LIHEAP / LOW-INCOME ELIGIBILITY (SET BY MTRDISC).
           05  CM-LIHEAP-FLG           PIC X(01).
           05  CM-LIHEAP-EXPIRES       PIC 9(08).
           05  CM-LATE-COUNT-12M       PIC 9(02).
           05  CM-SHUTOFF-FLG          PIC X(01).
           05  CM-FILLER               PIC X(160).

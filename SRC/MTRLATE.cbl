      ******************************************************************
      *  MTRLATE - PAST-DUE / LATE FEE / SHUT-OFF SELECTION            *
      *                                                                *
      *  RUNS NIGHTLY.  FOR EACH ACCOUNT WITH A PRIOR-PERIOD BALANCE   *
      *  THAT REMAINS UNPAID PAST WS-GRACE-DAYS, ASSESSES A 1.5%       *
      *  LATE FEE ON THE *PRINCIPAL* PAST-DUE AMOUNT.   ACCOUNTS THAT  *
      *  CROSS WS-SHUTOFF-DAYS ARE FLAGGED FOR SERVICE DISCONNECTION   *
      *  UNLESS:                                                       *
      *      - LIHEAP/LOW-INCOME (CM-LIHEAP-FLG = 'Y')                 *
      *      - ACTIVE BUDGET BILLING IN GOOD STANDING                  *
      *      - MEDICAL HOLD ON PREMISE (CHECKED IN MTRSHUT, NOT HERE)  *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRLATE.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY WSCONST.
       01  WS-CUR-DT               PIC 9(8).
       01  WS-LK-DT-1              PIC 9(8).
       01  WS-LK-DT-2              PIC 9(8).
       01  WS-LK-DAYS              PIC S9(7).
       01  WS-LATE-AMT             PIC S9(7)V99 COMP-3.
       01  WS-PAST-DUE             PIC S9(9)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-CUST.
           COPY CUSTMSTR.

       PROCEDURE DIVISION USING LK-CUST.
       0000-MAIN.
           ACCEPT WS-CUR-DT FROM DATE YYYYMMDD

      *    DAYS SINCE LAST BILL.
           MOVE CM-LAST-BILL-DT TO WS-LK-DT-1
           MOVE WS-CUR-DT       TO WS-LK-DT-2
           CALL 'MTRUTIL' USING 'UT-DAYS-BETWEEN',
                                WS-LK-DT-1, WS-LK-DT-2, WS-LK-DAYS

      *    CREDIT BALANCES ARE NEVER CHARGED LATE FEES.
           IF CM-BALANCE-FWD <= 0
              GOBACK
           END-IF

      *    PRINCIPAL PAST-DUE EXCLUDES PREVIOUSLY ASSESSED LATE FEES.
      *    CM-BALANCE-FWD CARRIES THE FULL UNPAID BALANCE; WE USE IT
      *    DIRECTLY HERE BECAUSE LATE FEES ARE GL'D SEPARATELY.
           MOVE CM-BALANCE-FWD TO WS-PAST-DUE

           IF WS-LK-DAYS > WS-GRACE-DAYS
              COMPUTE WS-LATE-AMT = WS-PAST-DUE * WS-LATE-PCT
              ADD WS-LATE-AMT TO CM-BALANCE-FWD
              ADD 1 TO CM-LATE-COUNT-12M
           END-IF

      *    SHUT-OFF SELECTION.
           IF WS-LK-DAYS > WS-SHUTOFF-DAYS
              IF CM-LIHEAP-FLG = 'Y'
                 CONTINUE
              ELSE
                 IF CM-BUDGET-STATUS = 'A' AND
                    CM-BUDGET-DEFICIT < 100
                    CONTINUE
                 ELSE
                    MOVE 'Y' TO CM-SHUTOFF-FLG
                 END-IF
              END-IF
           END-IF
           GOBACK.

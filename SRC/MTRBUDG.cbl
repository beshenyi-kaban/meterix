      ******************************************************************
      *  MTRBUDG - BUDGET BILLING (LEVELIZED PAYMENT) RECALC           *
      *                                                                *
      *  RUN MONTHLY (ANNIVERSARY-DRIVEN) FOR ENROLLED ACCOUNTS:       *
      *      1. PULL TRAILING 12 MONTHS OF BILLED USAGE.               *
      *      2. AVERAGE -> TARGET MONTHLY AMOUNT.                      *
      *      3. APPLY DEFICIT ROLLOVER (1/12 OF TRUE-UP).              *
      *      4. WRITE NEW CM-BUDGET-AMT.                               *
      *                                                                *
      *  PER PUC TARIFF, ALL 12 MONTHS ARE INCLUDED IN THE AVERAGE,    *
      *  INCLUDING ESTIMATED BILLS, TO AVOID UNDERWEIGHTING SUMMER.    *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRBUDG.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY WSCONST.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       01  WS-ACCT                 PIC X(12).
       01  WS-SUM                  PIC S9(11)V99 COMP-3.
       01  WS-CNT                  PIC 9(03).
       01  WS-AVG                  PIC S9(7)V99 COMP-3.
       01  WS-NEW-BUDGET           PIC S9(7)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-CUST.
           COPY CUSTMSTR.

       PROCEDURE DIVISION USING LK-CUST.
       0000-MAIN.
           IF CM-BUDGET-STATUS NOT = 'A'
              GOBACK
           END-IF

           MOVE CM-ACCT-NO TO WS-ACCT

      *    PULL THE LAST 12 MONTHS OF BILLED CHARGES, EXCLUDING
      *    REVERSALS, FROM THE BILL HISTORY TABLE.   ESTIMATED
      *    BILLS ARE FLAGGED VIA BH_EST_FLG = 'E'.
           EXEC SQL
              SELECT  COALESCE(SUM(BH_TOTAL_DUE), 0),
                      COUNT(*)
                INTO :WS-SUM, :WS-CNT
                FROM  BILLHIST
               WHERE  BH_ACCT_NO = :WS-ACCT
                 AND  BH_EST_FLG <> 'E'
                 AND  BH_BILL_DT >= CURRENT DATE - 12 MONTHS
           END-EXEC

           IF SQLCODE NOT = 0 OR WS-CNT = 0
              GOBACK
           END-IF

           COMPUTE WS-AVG = WS-SUM / WS-CNT

      *    DEFICIT TRUE-UP - SPREAD ANY ROLLOVER OVER THE NEXT YEAR.
           COMPUTE WS-NEW-BUDGET =
                   WS-AVG + (CM-BUDGET-DEFICIT / 12)

      *    PUC RULE 21-7(B):  RECALC MAY NOT INCREASE THE BUDGET
      *    AMOUNT BY MORE THAN 25% IN A SINGLE STEP.
           IF WS-NEW-BUDGET > (CM-BUDGET-AMT * 1.25)
              COMPUTE WS-NEW-BUDGET = CM-BUDGET-AMT * 1.25
           END-IF

           MOVE WS-NEW-BUDGET TO CM-BUDGET-AMT
           GOBACK.

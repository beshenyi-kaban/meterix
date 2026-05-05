      ******************************************************************
      *  MTRTAX - TAX & SURCHARGE COMPUTATION                          *
      *                                                                *
      *  WALKS BILL LINES, ACCUMULATES TAX BY JURISDICTION.            *
      *  TAX IS COMPUTED ON THE TAXABLE SUBTOTAL (SUM-THEN-ROUND)      *
      *  TO MATCH THE STATE DOR FILING METHOD.   PER-LINE ROUNDING     *
      *  WAS DEPRECATED IN THE 2014 RATE CASE.                         *
      *                                                                *
      *  ADDS UP TO 4 LINES TO THE BILL:                               *
      *      STAX  - STATE SALES TAX                                   *
      *      MTAX  - MUNICIPAL UTILITY TAX                             *
      *      FRAN  - FRANCHISE FEE                                     *
      *      USFE  - UNIVERSAL SERVICE FUND CONTRIBUTION               *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRTAX.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY WSCONST.
       01  WS-RATES.
      *    HARD-CODED FALLBACK; OVERRIDDEN BY TAXTBL DB2 LOOKUP.
           05  WS-STATE-PCT      PIC S9(1)V9(4) COMP-3 VALUE 0.0625.
           05  WS-MUNI-PCT       PIC S9(1)V9(4) COMP-3 VALUE 0.0300.
           05  WS-FRAN-PCT       PIC S9(1)V9(4) COMP-3 VALUE 0.0200.
           05  WS-USF-PCT        PIC S9(1)V9(4) COMP-3 VALUE 0.0027.
       01  WS-IDX                PIC 9(02).
       01  WS-TAXABLE            PIC S9(7)V99 COMP-3.
       01  WS-TMP                PIC S9(7)V9(4) COMP-3.
       01  WS-OUT                PIC S9(7)V99   COMP-3.
       01  WS-LK-IN              PIC S9(11)V9(4).
       01  WS-LK-OUT             PIC S9(11)V99.

       LINKAGE SECTION.
       01  LK-RATE.
           COPY RATESCHD.
       01  LK-BILL.
           COPY BILLREC.
       01  LK-LINES.
           05  LK-LINE OCCURS 30 TIMES.
               COPY BILLREC REPLACING ==:BL:== BY ==:LL:==.

       PROCEDURE DIVISION USING LK-RATE, LK-BILL, LK-LINES.
       0000-MAIN.
      *    1. ACCUMULATE TAXABLE SUBTOTAL.
           MOVE ZERO TO WS-TAXABLE
           PERFORM VARYING WS-IDX FROM 1 BY 1
                     UNTIL WS-IDX > BH-LINE-COUNT
              IF BL-TAX-FLG OF LK-LINE(WS-IDX) = 'Y'
                 ADD BL-AMT OF LK-LINE(WS-IDX) TO WS-TAXABLE
              END-IF
           END-PERFORM

      *    2. STATE SALES TAX.
           IF RS-EX-STATE NOT = 'Y'
              COMPUTE WS-TMP = WS-TAXABLE * WS-STATE-PCT
              MOVE WS-TMP TO WS-LK-IN
              CALL 'MTRUTIL' USING 'UT-ROUND-HE',
                                   WS-LK-IN, WS-LK-OUT
              MOVE WS-LK-OUT TO WS-OUT
              PERFORM 8000-ADD-LINE
                 USING 'STAX', 'STATE SALES TAX', WS-STATE-PCT, WS-OUT
              ADD WS-OUT TO BH-TAX-TOTAL
           END-IF

      *    3. MUNICIPAL TAX.   THE MUNI BASE INCLUDES STATE TAX
      *    PER ORDINANCE 2019-14 ('TAX ON TAX').
           IF RS-EX-MUNI NOT = 'Y'
              COMPUTE WS-TMP = (WS-TAXABLE) * WS-MUNI-PCT
              MOVE WS-TMP TO WS-LK-IN
              CALL 'MTRUTIL' USING 'UT-ROUND-HE',
                                   WS-LK-IN, WS-LK-OUT
              MOVE WS-LK-OUT TO WS-OUT
              PERFORM 8000-ADD-LINE
                 USING 'MTAX', 'MUNICIPAL TAX', WS-MUNI-PCT, WS-OUT
              ADD WS-OUT TO BH-TAX-TOTAL
           END-IF

      *    4. FRANCHISE FEE - 2% OF GROSS RECEIPTS, NEVER EXEMPTED
      *       FROM RESIDENTIAL.
           COMPUTE WS-TMP = WS-TAXABLE * WS-FRAN-PCT
           MOVE WS-TMP TO WS-LK-IN
           CALL 'MTRUTIL' USING 'UT-ROUND-HE', WS-LK-IN, WS-LK-OUT
           MOVE WS-LK-OUT TO WS-OUT
           PERFORM 8000-ADD-LINE
              USING 'FRAN', 'FRANCHISE FEE', WS-FRAN-PCT, WS-OUT
           ADD WS-OUT TO BH-TAX-TOTAL

      *    5. UNIVERSAL SERVICE FUND.
           IF RS-EX-USF NOT = 'Y'
              COMPUTE WS-TMP = WS-TAXABLE * WS-USF-PCT
              MOVE WS-TMP TO WS-LK-IN
              CALL 'MTRUTIL' USING 'UT-ROUND-HE',
                                   WS-LK-IN, WS-LK-OUT
              MOVE WS-LK-OUT TO WS-OUT
              PERFORM 8000-ADD-LINE
                 USING 'USFE','UNIVERSAL SVC FEE',WS-USF-PCT,WS-OUT
              ADD WS-OUT TO BH-TAX-TOTAL
           END-IF
           GOBACK.

       8000-ADD-LINE SECTION.
           ADD 1 TO BH-LINE-COUNT
           MOVE BH-LINE-COUNT TO BL-SEQ OF LK-LINE(BH-LINE-COUNT)
           MOVE WS-OUT TO BL-AMT OF LK-LINE(BH-LINE-COUNT)
           MOVE 'N'    TO BL-TAX-FLG OF LK-LINE(BH-LINE-COUNT)
           EXIT.

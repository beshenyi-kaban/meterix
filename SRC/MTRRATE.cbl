      ******************************************************************
      *  MTRRATE - TIERED / TOU RATE COMPUTATION                       *
      *                                                                *
      *  GIVEN A CONSREC AND THE EFFECTIVE-DATED RATE SCHEDULE,        *
      *  PRODUCES BILL LINES FOR:                                      *
      *      - CUSTOMER CHARGE (FLAT)                                  *
      *      - TIER 1..N ENERGY CHARGE                                 *
      *      - FUEL ADJUSTMENT (PER-KWH, ALL USAGE)                    *
      *      - MINIMUM CHARGE TRUE-UP                                  *
      *  AND APPENDS THEM TO BILL-HEADER VIA CALL.                     *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRRATE.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY WSCONST.
       01  WS-IDX                  PIC 9.
       01  WS-LOWER                PIC 9(7).
       01  WS-UPPER                PIC 9(7).
       01  WS-IN-TIER              PIC S9(7) COMP-3.
       01  WS-REMAIN               PIC S9(7) COMP-3.
       01  WS-LINE-AMT             PIC S9(7)V99 COMP-3.
       01  WS-ENERGY-TOTAL         PIC S9(7)V99 COMP-3.
       01  WS-FUEL-AMT             PIC S9(7)V99 COMP-3.
       01  WS-MIN-DELTA            PIC S9(7)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-CONS.
           05  LK-KWH              PIC S9(7) COMP-3.
           05  LK-PEAK             PIC S9(7) COMP-3.
           05  LK-OFFPK            PIC S9(7) COMP-3.
           05  LK-SHLDR            PIC S9(7) COMP-3.
           05  LK-DAYS             PIC 9(03).
           05  LK-TOU-FLG          PIC X(01).
       01  LK-RATE.
           COPY RATESCHD.
       01  LK-BILL.
           COPY BILLREC.

       PROCEDURE DIVISION USING LK-CONS, LK-RATE, LK-BILL.
       0000-MAIN.
      *    LINE 1: CUSTOMER CHARGE (FIXED, ALWAYS BILLED).
           ADD 1 TO BH-LINE-COUNT
           MOVE BH-LINE-COUNT TO BL-SEQ
           MOVE 'CUST'           TO BL-CODE
           MOVE 'CUSTOMER CHARGE' TO BL-DESC
           MOVE 1                TO BL-QTY
           MOVE RS-CUSTOMER-CHG  TO BL-RATE
           MOVE RS-CUSTOMER-CHG  TO BL-AMT
           MOVE 'Y'              TO BL-TAX-FLG
           ADD BL-AMT TO BH-CURRENT-CHG

      *    TIERED ENERGY CHARGE.
      *    TIERS ARE [LOWER, UPPER) - LOWER INCLUSIVE, UPPER EXCLUSIVE.
      *    THE TOP TIER USES UPPER = 9999999.
           MOVE ZERO TO WS-LOWER
           MOVE LK-KWH TO WS-REMAIN
           MOVE ZERO TO WS-ENERGY-TOTAL
           PERFORM VARYING WS-IDX FROM 1 BY 1
                     UNTIL WS-IDX > 5 OR WS-REMAIN <= 0
              MOVE RS-TIER-LIMIT(WS-IDX) TO WS-UPPER
              IF LK-KWH > WS-UPPER
                 COMPUTE WS-IN-TIER = WS-UPPER - WS-LOWER
              ELSE
                 COMPUTE WS-IN-TIER = LK-KWH - WS-LOWER
              END-IF
              IF WS-IN-TIER > 0
                 COMPUTE WS-LINE-AMT =
                          WS-IN-TIER * RS-TIER-RATE(WS-IDX)
                 ADD 1 TO BH-LINE-COUNT
                 MOVE BH-LINE-COUNT TO BL-SEQ
                 MOVE 'TIER'        TO BL-CODE
                 MOVE 'ENERGY TIER' TO BL-DESC
                 MOVE WS-IN-TIER         TO BL-QTY
                 MOVE RS-TIER-RATE(WS-IDX) TO BL-RATE
                 MOVE WS-LINE-AMT        TO BL-AMT
                 MOVE 'Y'                TO BL-TAX-FLG
                 ADD WS-LINE-AMT TO WS-ENERGY-TOTAL
                 SUBTRACT WS-IN-TIER FROM WS-REMAIN
              END-IF
              MOVE WS-UPPER TO WS-LOWER
           END-PERFORM
           ADD WS-ENERGY-TOTAL TO BH-CURRENT-CHG

      *    FUEL ADJUSTMENT - APPLIED TO ALL KWH, PASS-THROUGH, NOT
      *    SUBJECT TO STATE SALES TAX (PUC RULE 220-3.04).
           COMPUTE WS-FUEL-AMT = LK-KWH * RS-FUEL-ADJ
           ADD 1 TO BH-LINE-COUNT
           MOVE BH-LINE-COUNT TO BL-SEQ
           MOVE 'FUEL'              TO BL-CODE
           MOVE 'FUEL ADJUSTMENT'   TO BL-DESC
           MOVE LK-KWH              TO BL-QTY
           MOVE RS-FUEL-ADJ         TO BL-RATE
           MOVE WS-FUEL-AMT         TO BL-AMT
           MOVE 'Y'                 TO BL-TAX-FLG
           ADD WS-FUEL-AMT TO BH-CURRENT-CHG

      *    MINIMUM CHARGE TRUE-UP.
           IF BH-CURRENT-CHG < RS-MIN-CHG
              COMPUTE WS-MIN-DELTA = RS-MIN-CHG - BH-CURRENT-CHG
              ADD 1 TO BH-LINE-COUNT
              MOVE BH-LINE-COUNT TO BL-SEQ
              MOVE 'MINC'             TO BL-CODE
              MOVE 'MINIMUM BILL ADJ' TO BL-DESC
              MOVE 1                  TO BL-QTY
              MOVE WS-MIN-DELTA       TO BL-RATE
              MOVE WS-MIN-DELTA       TO BL-AMT
              MOVE 'Y'                TO BL-TAX-FLG
              ADD WS-MIN-DELTA TO BH-CURRENT-CHG
           END-IF
           GOBACK.

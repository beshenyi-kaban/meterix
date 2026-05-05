      ******************************************************************
      *  MTRUTIL - SHARED UTILITY SUBPROGRAMS                          *
      *                                                                *
      *  ENTRY POINTS:                                                 *
      *     UT-DAYS-BETWEEN   COUNT CALENDAR DAYS, INCL ENDPOINTS      *
      *     UT-DATE-ADD       ADD N DAYS TO YYYYMMDD                   *
      *     UT-OVERPUNCH      DECODE TRAILING SIGN OVERPUNCH           *
      *     UT-ROUND-HE       BANKER'S (HALF-EVEN) ROUND TO 2 DEC      *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRUTIL.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-WORK.
           05  WS-INT-DT-1             PIC S9(9) COMP.
           05  WS-INT-DT-2             PIC S9(9) COMP.
           05  WS-DELTA                PIC S9(9) COMP.
           05  WS-Y                    PIC 9(4).
           05  WS-M                    PIC 9(2).
           05  WS-D                    PIC 9(2).
           05  WS-LASTCHAR             PIC X.
           05  WS-LASTDIG              PIC 9.
           05  WS-AMT-X9               PIC S9(11)V9(4) COMP-3.
           05  WS-CENTS                PIC S9(13)    COMP-3.
           05  WS-FRAC                 PIC S9(4)     COMP-3.

       LINKAGE SECTION.
       01  LK-DT-1                     PIC 9(8).
       01  LK-DT-2                     PIC 9(8).
       01  LK-N                        PIC S9(5).
       01  LK-RESULT-DT                PIC 9(8).
       01  LK-DAYS                     PIC S9(7).
       01  LK-DISP                     PIC X(7).
       01  LK-NUM                      PIC S9(7).
       01  LK-IN-AMT                   PIC S9(11)V9(4).
       01  LK-OUT-AMT                  PIC S9(11)V99.

       PROCEDURE DIVISION.

      *-----------------------------------------------------------------
      *  UT-DAYS-BETWEEN: RETURNS LK-DAYS = (LK-DT-2 - LK-DT-1) + 1
      *  THE READ-TO-BILL WINDOW IS INCLUSIVE OF BOTH ENDPOINTS, SO WE
      *  ADD ONE TO THE INTEGER-OF-DATE DIFFERENCE.
      *-----------------------------------------------------------------
       UT-DAYS-BETWEEN SECTION.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(LK-DT-1)
           COMPUTE WS-INT-DT-2 = FUNCTION INTEGER-OF-DATE(LK-DT-2)
           COMPUTE LK-DAYS = WS-INT-DT-2 - WS-INT-DT-1
           GOBACK.

      *-----------------------------------------------------------------
      *  UT-DATE-ADD: LK-RESULT-DT := LK-DT-1 + LK-N DAYS
      *-----------------------------------------------------------------
       UT-DATE-ADD SECTION.
           COMPUTE WS-INT-DT-1 = FUNCTION INTEGER-OF-DATE(LK-DT-1)
                                  + LK-N
           COMPUTE LK-RESULT-DT = FUNCTION DATE-OF-INTEGER(WS-INT-DT-1)
           GOBACK.

      *-----------------------------------------------------------------
      *  UT-OVERPUNCH: DECODE A 7-CHAR DISPLAY-NUMERIC FIELD WHOSE
      *  LAST BYTE MAY CARRY A TRAILING SIGN (J..R = NEG 1..9,
      *  } = -0;  A..I = POS 1..9,  { = +0).
      *  RETURNS A SIGNED INTEGER IN LK-NUM.
      *-----------------------------------------------------------------
       UT-OVERPUNCH SECTION.
           MOVE LK-DISP(7:1) TO WS-LASTCHAR
           EVALUATE WS-LASTCHAR
              WHEN '{'  MOVE 0 TO WS-LASTDIG
              WHEN 'A'  MOVE 1 TO WS-LASTDIG
              WHEN 'B'  MOVE 2 TO WS-LASTDIG
              WHEN 'C'  MOVE 3 TO WS-LASTDIG
              WHEN 'D'  MOVE 4 TO WS-LASTDIG
              WHEN 'E'  MOVE 5 TO WS-LASTDIG
              WHEN 'F'  MOVE 6 TO WS-LASTDIG
              WHEN 'G'  MOVE 7 TO WS-LASTDIG
              WHEN 'H'  MOVE 8 TO WS-LASTDIG
              WHEN 'I'  MOVE 9 TO WS-LASTDIG
              WHEN '}'  MOVE 0 TO WS-LASTDIG
              WHEN 'J'  MOVE 1 TO WS-LASTDIG
              WHEN 'K'  MOVE 2 TO WS-LASTDIG
              WHEN 'L'  MOVE 3 TO WS-LASTDIG
              WHEN 'M'  MOVE 4 TO WS-LASTDIG
              WHEN 'N'  MOVE 5 TO WS-LASTDIG
              WHEN 'O'  MOVE 6 TO WS-LASTDIG
              WHEN 'P'  MOVE 7 TO WS-LASTDIG
              WHEN 'Q'  MOVE 8 TO WS-LASTDIG
              WHEN 'R'  MOVE 9 TO WS-LASTDIG
              WHEN OTHER MOVE FUNCTION NUMVAL(LK-DISP(7:1))
                                                    TO WS-LASTDIG
           END-EVALUATE
           COMPUTE LK-NUM = FUNCTION NUMVAL(LK-DISP(1:6)) * 10
                            + WS-LASTDIG
           IF WS-LASTCHAR >= 'J' AND WS-LASTCHAR <= 'R'
              COMPUTE LK-NUM = -LK-NUM
           END-IF
           GOBACK.

      *-----------------------------------------------------------------
      *  UT-ROUND-HE:  BANKER'S ROUNDING TO 2 DECIMAL PLACES.
      *  PUC TARIFF FILING SPECIFIES HALF-EVEN ON FINAL BILL TOTAL.
      *  WE TRUNCATE TO INTEGER CENTS, THEN BUMP BY ONE WHEN THE
      *  FRACTIONAL PART IS STRICTLY GREATER THAN 0.5;  ON EXACTLY
      *  0.5 WE ROUND TOWARDS THE EVEN CENT.
      *-----------------------------------------------------------------
       UT-ROUND-HE SECTION.
           COMPUTE WS-CENTS = LK-IN-AMT * 100
           COMPUTE WS-FRAC  = (LK-IN-AMT * 10000) - (WS-CENTS * 100)
           IF WS-FRAC > 50
              ADD 1 TO WS-CENTS
           ELSE
              IF WS-FRAC = 50
                 IF FUNCTION MOD(WS-CENTS, 2) NOT = 0
                    ADD 1 TO WS-CENTS
                 END-IF
              END-IF
           END-IF
           COMPUTE LK-OUT-AMT = WS-CENTS / 100
           GOBACK.

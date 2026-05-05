      ******************************************************************
      *  MTRCONS - CONSUMPTION (KWH) DERIVATION                        *
      *                                                                *
      *  PAIRS A VALIDATED READ WITH THE PRIOR-CYCLE READ STORED ON    *
      *  CUSTMSTR.  HANDLES ROLLOVER (METER WRAPS AT 10**MM-DIGITS),   *
      *  CT/PT MULTIPLIERS, AND PRORATION FOR PARTIAL-MONTH STARTS.    *
      *                                                                *
      *  OUTPUT:  CONSREC PASSED IN-CORE TO MTRRATE.                   *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRCONS.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT VLDREAD-F  ASSIGN TO VLDREAD
                  FILE STATUS IS WS-VLD-STAT.
           SELECT CUSTMSTR-F ASSIGN TO CUSTMSTR
                  ORGANIZATION IS INDEXED ACCESS IS DYNAMIC
                  RECORD KEY IS CM-ACCT-NO
                  FILE STATUS IS WS-CUST-STAT.
           SELECT METRMSTR-F ASSIGN TO METRMSTR
                  ORGANIZATION IS INDEXED ACCESS IS DYNAMIC
                  RECORD KEY IS MM-METER-NO
                  FILE STATUS IS WS-METR-STAT.
           SELECT CONSOUT-F  ASSIGN TO CONSOUT
                  FILE STATUS IS WS-CON-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD  VLDREAD-F.
       01  VLDREAD-REC.
           05  VR-METER-NO         PIC X(10).
           05  VR-ACCT-NO          PIC X(12).
           05  VR-READ-DT          PIC 9(08).
           05  VR-PREV-DT          PIC 9(08).
           05  VR-PREV-VAL         PIC 9(07).
           05  VR-CURR-VAL         PIC 9(07).
           05  VR-DELTA            PIC S9(7) COMP-3.
           05  VR-MULTIPLIER       PIC 9(03)V9(02).
           05  VR-KWH              PIC S9(7) COMP-3.
           05  VR-TYPE             PIC X(01).
           05  VR-FILLER           PIC X(40).
       FD  CUSTMSTR-F.
           COPY CUSTMSTR.
       FD  METRMSTR-F.
           COPY METRMSTR.
       FD  CONSOUT-F.
       01  CONSOUT-REC.
           05  CO-ACCT-NO         PIC X(12).
           05  CO-METER-NO        PIC X(10).
           05  CO-FROM-DT         PIC 9(08).
           05  CO-TO-DT           PIC 9(08).
           05  CO-DAYS            PIC 9(03).
           05  CO-PREV-VAL        PIC 9(07).
           05  CO-CURR-VAL        PIC 9(07).
           05  CO-RAW-DELTA       PIC S9(7) COMP-3.
           05  CO-KWH             PIC S9(7) COMP-3.
           05  CO-PEAK-KWH        PIC S9(7) COMP-3.
           05  CO-OFFPK-KWH       PIC S9(7) COMP-3.
           05  CO-SHLDR-KWH       PIC S9(7) COMP-3.
           05  CO-DEMAND-KW       PIC 9(05)V99.
           05  CO-FILLER          PIC X(50).

       WORKING-STORAGE SECTION.
       COPY WSCONST.
       01  WS-CON-STAT             PIC X(02).
       01  WS-EOF                  PIC X VALUE 'N'.
       01  WS-DELTA                PIC S9(9) COMP.
       01  WS-ROLLOVER             PIC 9(9)  COMP.
       01  WS-DIGITS               PIC 9.
       01  WS-LK-DT-1              PIC 9(8).
       01  WS-LK-DT-2              PIC 9(8).
       01  WS-LK-DAYS              PIC S9(7).
       01  WS-PRORATE              PIC S9(3)V9(4) COMP-3.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  VLDREAD-F CUSTMSTR-F METRMSTR-F
                OUTPUT CONSOUT-F
           PERFORM UNTIL WS-EOF = 'Y'
              READ VLDREAD-F
                 AT END MOVE 'Y' TO WS-EOF
                 NOT AT END
                    PERFORM 2000-DERIVE
              END-READ
           END-PERFORM
           CLOSE VLDREAD-F CUSTMSTR-F METRMSTR-F CONSOUT-F
           GOBACK.

       2000-DERIVE SECTION.
           MOVE VR-ACCT-NO TO CM-ACCT-NO
           READ CUSTMSTR-F
              INVALID KEY EXIT SECTION
           END-READ

           MOVE VR-METER-NO TO MM-METER-NO
           READ METRMSTR-F
              INVALID KEY EXIT SECTION
           END-READ

      *    COMPUTE RAW DELTA, ADJUSTING FOR ROLLOVER WHEN THE METER
      *    HAS WRAPPED PAST 10**MM-DIGITS BETWEEN CYCLES.
           COMPUTE WS-DELTA = VR-CURR-VAL - CM-LAST-READ-VAL
           IF WS-DELTA < 0
              MOVE 1 TO WS-ROLLOVER
              MOVE MM-DIGITS TO WS-DIGITS
              PERFORM WS-DIGITS TIMES
                 MULTIPLY 10 BY WS-ROLLOVER
              END-PERFORM
              ADD WS-ROLLOVER TO WS-DELTA
           END-IF

      *    APPLY CT/PT MULTIPLIER (RESIDENTIAL = 1.00 AS A RULE).
           COMPUTE CO-KWH = WS-DELTA * MM-MULTIPLIER

      *    NUMBER OF SERVICE DAYS IN THIS BILL PERIOD.
           MOVE CM-LAST-READ-DT TO WS-LK-DT-1
           MOVE VR-READ-DT      TO WS-LK-DT-2
           CALL 'MTRUTIL' USING 'UT-DAYS-BETWEEN',
                                WS-LK-DT-1, WS-LK-DT-2, WS-LK-DAYS

      *    PARTIAL-PERIOD PRORATION:  WHEN THE SERVICE START DATE
      *    FALLS INSIDE THE READ WINDOW (NEW CONNECT MID-CYCLE), WE
      *    SCALE USAGE BY DAYS-IN-SERVICE / DAYS-IN-WINDOW.
           IF CM-SVC-START-DT > CM-LAST-READ-DT
              MOVE CM-SVC-START-DT TO WS-LK-DT-1
              MOVE VR-READ-DT      TO WS-LK-DT-2
              CALL 'MTRUTIL' USING 'UT-DAYS-BETWEEN',
                                   WS-LK-DT-1, WS-LK-DT-2,
                                   WS-LK-DAYS
              COMPUTE WS-PRORATE = WS-LK-DAYS / WS-LK-DAYS
              COMPUTE CO-KWH = CO-KWH * WS-PRORATE
           END-IF

      *    TOU SPLIT, WHEN AVAILABLE.
           IF MM-TOU-FLG = 'Y'
              MOVE VR-PREV-VAL TO CO-PREV-VAL
              COMPUTE CO-PEAK-KWH  = CO-KWH * 0.40
              COMPUTE CO-OFFPK-KWH = CO-KWH * 0.45
              COMPUTE CO-SHLDR-KWH = CO-KWH * 0.15
           END-IF

           MOVE VR-ACCT-NO  TO CO-ACCT-NO
           MOVE VR-METER-NO TO CO-METER-NO
           MOVE CM-LAST-READ-DT TO CO-FROM-DT
           MOVE VR-READ-DT      TO CO-TO-DT
           MOVE WS-LK-DAYS      TO CO-DAYS
           MOVE CM-LAST-READ-VAL TO CO-PREV-VAL
           MOVE VR-CURR-VAL      TO CO-CURR-VAL
           MOVE WS-DELTA         TO CO-RAW-DELTA
           WRITE CONSOUT-REC

      *    UPDATE CUSTMSTR LAST READ FOR NEXT CYCLE.
           MOVE VR-CURR-VAL TO CM-LAST-READ-VAL
           MOVE VR-READ-DT  TO CM-LAST-READ-DT
           REWRITE CUSTMSTR-REC.

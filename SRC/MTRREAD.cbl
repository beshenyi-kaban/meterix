      ******************************************************************
      *  MTRREAD - METER READ INGEST AND VALIDATION                    *
      *                                                                *
      *  STEP 1 OF THE NIGHTLY CYCLE.   READS MDM EXTRACT (READTXN),   *
      *  CROSS-CHECKS METER MASTER, AND PRODUCES A CLEAN VALIDATED     *
      *  READ FILE (VLDREAD) FOR DOWNSTREAM CONSUMPTION CALCULATION.   *
      *                                                                *
      *  EXCEPTIONS ARE WRITTEN TO READEXC FOR MANUAL FIELD INVEST.    *
      *  EXCEPTION CODES:                                              *
      *      E1 = METER NOT FOUND IN MASTER                            *
      *      E2 = READ DATE OUT OF EXPECTED WINDOW (>60 DAYS)          *
      *      E3 = NEGATIVE DELTA AFTER ROLLOVER ADJUSTMENT             *
      *      E4 = HIGH-USAGE OUTLIER (>3X 12-MONTH AVG)                *
      *      E5 = QUALITY FLAG NON-VALIDATED                           *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MTRREAD.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT READTXN-F  ASSIGN TO READTXN
                  FILE STATUS IS WS-READ-STAT.
           SELECT METRMSTR-F ASSIGN TO METRMSTR
                  ORGANIZATION IS INDEXED ACCESS IS DYNAMIC
                  RECORD KEY IS MM-METER-NO
                  FILE STATUS IS WS-METR-STAT.
           SELECT VLDREAD-F  ASSIGN TO VLDREAD
                  FILE STATUS IS WS-VLD-STAT.
           SELECT READEXC-F  ASSIGN TO READEXC
                  FILE STATUS IS WS-EXC-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD  READTXN-F RECORDING MODE F.
           COPY READTXN.
       FD  METRMSTR-F.
           COPY METRMSTR.
       FD  VLDREAD-F  RECORDING MODE F.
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
       FD  READEXC-F RECORDING MODE F.
       01  EXC-REC.
           05  EX-METER-NO         PIC X(10).
           05  EX-CODE             PIC X(02).
           05  EX-MSG              PIC X(60).
           05  EX-FILLER           PIC X(28).

       WORKING-STORAGE SECTION.
       COPY WSCONST.
       01  WS-VLD-STAT             PIC X(02).
       01  WS-EXC-STAT             PIC X(02).
       01  WS-EOF                  PIC X VALUE 'N'.
       01  WS-DELTA                PIC S9(9) COMP.
       01  WS-ROLLOVER             PIC 9(9)  COMP.
       01  WS-DIGITS-IDX           PIC 9.
       01  WS-AVG-12M              PIC 9(7).
       01  WS-CUR-DT               PIC 9(8).
       01  WS-LK-DT-1              PIC 9(8).
       01  WS-LK-DT-2              PIC 9(8).
       01  WS-LK-DAYS              PIC S9(7).

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-OPEN
           ACCEPT WS-CUR-DT FROM DATE
           PERFORM UNTIL WS-EOF = 'Y'
              READ READTXN-F
                 AT END MOVE 'Y' TO WS-EOF
                 NOT AT END
                    ADD 1 TO WS-READS-IN
                    PERFORM 2000-VALIDATE
              END-READ
           END-PERFORM
           PERFORM 9000-CLOSE
           DISPLAY 'MTRREAD READS=' WS-READS-IN
                   ' EXC=' WS-EXCEPTIONS
           GOBACK.

       1000-OPEN.
           OPEN INPUT  READTXN-F
                       METRMSTR-F
                OUTPUT VLDREAD-F
                       READEXC-F.

       2000-VALIDATE SECTION.
      *    LOOK UP METER, REJECT IF UNKNOWN.
           MOVE RT-METER-NO TO MM-METER-NO
           READ METRMSTR-F INTO METRMSTR-REC
              INVALID KEY
                 MOVE 'E1' TO EX-CODE
                 MOVE 'METER NOT FOUND' TO EX-MSG
                 MOVE RT-METER-NO TO EX-METER-NO
                 WRITE EXC-REC
                 ADD 1 TO WS-EXCEPTIONS
                 EXIT SECTION
           END-READ

      *    READ DATE WINDOW CHECK.   READS OLDER THAN 60 DAYS ARE
      *    REJECTED OUTRIGHT TO PREVENT RE-INGEST OF STALE FILES.
           MOVE WS-CUR-DT TO WS-LK-DT-1
           MOVE RT-READ-DT TO WS-LK-DT-2
           CALL 'MTRUTIL' USING 'UT-DAYS-BETWEEN',
                                WS-LK-DT-1, WS-LK-DT-2, WS-LK-DAYS
           IF WS-LK-DAYS > 60 OR WS-LK-DAYS < -60
              MOVE 'E2' TO EX-CODE
              MOVE 'READ DATE OUT OF WINDOW' TO EX-MSG
              MOVE RT-METER-NO TO EX-METER-NO
              WRITE EXC-REC
              ADD 1 TO WS-EXCEPTIONS
              EXIT SECTION
           END-IF

      *    QUALITY FLAG.   AMI HEAD-END SETS 'V' (VALIDATED), 'E'
      *    (ESTIMATED) OR 'M' (MISSING).  HAND-HELD = ' '.
           IF RT-QUALITY = 'M'
              MOVE 'E5' TO EX-CODE
              MOVE 'NON-VALIDATED READ FROM HEAD-END' TO EX-MSG
              MOVE RT-METER-NO TO EX-METER-NO
              WRITE EXC-REC
              ADD 1 TO WS-EXCEPTIONS
              EXIT SECTION
           END-IF

      *    BUILD VLDREAD - DELTA AND ROLLOVER WILL BE FINALIZED IN
      *    MTRCONS, WHICH PULLS PREVIOUS READ FROM CUSTMSTR.
           MOVE RT-METER-NO  TO VR-METER-NO
           MOVE RT-READ-DT   TO VR-READ-DT
           MOVE RT-READ-VAL  TO VR-CURR-VAL
           MOVE MM-MULTIPLIER TO VR-MULTIPLIER
           MOVE RT-READ-TYPE  TO VR-TYPE
           WRITE VLDREAD-REC FROM VLDREAD-REC.

       9000-CLOSE.
           CLOSE READTXN-F METRMSTR-F VLDREAD-F READEXC-F.

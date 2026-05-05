      ******************************************************************
      *  READTXN - METER READ TRANSACTION (FROM MDM EXTRACT)           *
      *  FB 200, ASCII FROM AMI HEAD-END, EBCDIC FROM FIELD HHC.       *
      *                                                                *
      *  RT-READ-VAL FOR HAND-HELD READS IS DISPLAY NUMERIC AND MAY    *
      *  CONTAIN AN OVERPUNCH SIGN IN THE LAST BYTE WHEN A METER       *
      *  REPLACEMENT YIELDS A NEGATIVE DELTA.   AMI READS DO NOT.      *
      ******************************************************************
       01  READTXN-REC.
           05  RT-METER-NO             PIC X(10).
           05  RT-READ-DT              PIC 9(08).
           05  RT-READ-TIME            PIC 9(06).
           05  RT-READ-TYPE            PIC X(01).
                88  RT-AMI                 VALUE 'A'.
                88  RT-HANDHELD            VALUE 'H'.
                88  RT-ESTIMATED           VALUE 'E'.
                88  RT-CUSTOMER            VALUE 'C'.
           05  RT-READ-VAL             PIC 9(07).
           05  RT-PEAK-VAL             PIC 9(07).
           05  RT-OFFPK-VAL            PIC 9(07).
           05  RT-SHLDR-VAL            PIC 9(07).
           05  RT-DEMAND-KW            PIC 9(05)V99.
           05  RT-QUALITY              PIC X(01).
           05  RT-SOURCE-ID            PIC X(20).
           05  RT-FILLER               PIC X(115).

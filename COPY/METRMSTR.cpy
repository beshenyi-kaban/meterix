      ******************************************************************
      *  METRMSTR  -  METER MASTER                                     *
      *               KEY = MM-METER-NO                                *
      *  CT/PT MULTIPLIER APPLIES TO COMMERCIAL & INDUSTRIAL ONLY.     *
      ******************************************************************
       01  METRMSTR-REC.
           05  MM-METER-NO             PIC X(10).
           05  MM-METER-TYPE           PIC X(02).
                88  MM-RES-MECH            VALUE 'RM'.
                88  MM-RES-AMI             VALUE 'RA'.
                88  MM-COMM                VALUE 'CM' 'CA'.
                88  MM-INDUSTRIAL          VALUE 'IM' 'IA'.
      *    NUMBER OF DIGITS ON THE METER FACE.  ROLLOVER OCCURS AT
      *    10**MM-DIGITS.   AMI METERS REPORT MM-DIGITS = 6.
           05  MM-DIGITS               PIC 9(01).
           05  MM-MULTIPLIER           PIC 9(03)V9(02).
           05  MM-INSTALL-DT           PIC 9(08).
           05  MM-LAST-TEST-DT         PIC 9(08).
           05  MM-FORM                 PIC X(03).
           05  MM-DEMAND-FLG           PIC X(01).
           05  MM-TOU-FLG              PIC X(01).
           05  MM-FILLER               PIC X(40).

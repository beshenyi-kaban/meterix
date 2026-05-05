      ******************************************************************
      *  RATESCHD - TARIFF / RATE SCHEDULE                             *
      *  KEY = RS-RATE-CODE + RS-EFF-DT                                *
      *                                                                *
      *  TIERS ARE INCLUSIVE OF THE LOWER BOUND, EXCLUSIVE OF THE      *
      *  UPPER BOUND.  THE TOP TIER HAS RS-TIER-LIMIT = 9999999 (CAP). *
      *                                                                *
      *  RS-FUEL-ADJ IS A PER-KWH ADJUSTMENT (CAN BE NEGATIVE) FILED   *
      *  QUARTERLY WITH THE PUC.  IT IS ALWAYS APPLIED TO TOTAL KWH    *
      *  AND IS *NOT* SUBJECT TO TIERED CALCULATION.                   *
      ******************************************************************
       01  RATESCHD-REC.
           05  RS-RATE-CODE            PIC X(06).
           05  RS-EFF-DT               PIC 9(08).
           05  RS-EXP-DT               PIC 9(08).
           05  RS-DESCRIPTION          PIC X(40).
           05  RS-CUSTOMER-CHG         PIC S9(5)V9(4) COMP-3.
           05  RS-MIN-CHG              PIC S9(5)V9(4) COMP-3.
           05  RS-FUEL-ADJ             PIC S9(1)V9(6) COMP-3.
           05  RS-TIERS OCCURS 5 TIMES.
               10  RS-TIER-LIMIT       PIC 9(7).
               10  RS-TIER-RATE        PIC S9(2)V9(6) COMP-3.
      *    TIME OF USE (TOU) MULTIPLIERS, USED ONLY IF MM-TOU-FLG='Y'.
           05  RS-TOU.
               10  RS-PEAK-MULT        PIC 9(1)V9(4).
               10  RS-OFFPK-MULT       PIC 9(1)V9(4).
               10  RS-SHLDR-MULT       PIC 9(1)V9(4).
      *    TAX EXEMPTION FLAGS - 'Y' MEANS THE LINE IS *NOT* TAXED.
           05  RS-TAX-EXEMPT.
               10  RS-EX-STATE         PIC X(01).
               10  RS-EX-MUNI          PIC X(01).
               10  RS-EX-FRANCHISE     PIC X(01).
               10  RS-EX-USF           PIC X(01).
           05  RS-FILLER               PIC X(60).

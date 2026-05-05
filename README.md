METERIX
=======

Electric utility customer information system (CIS) batch cycle.
Mainframe COBOL (IBM Enterprise COBOL 6.x, DB2 z/OS, VSAM, JCL).

Modules
-------

| Pgm      | Function                                                             |
|----------|----------------------------------------------------------------------|
| MTRREAD  | AMR/AMI meter read import, validation, exception routing             |
| MTRCONS  | Consumption derivation (rollover, multiplier, prorate)               |
| MTRRATE  | Tiered/TOU rate computation per service agreement                    |
| MTRTAX   | State, municipal & franchise tax + universal-service surcharge       |
| MTRBUDG  | Budget billing (levelized payment plan) recalculation                |
| MTRDISC  | LIHEAP / low-income tariff qualification                             |
| MTRLATE  | Past-due aging, late fee, shut-off candidate selection               |
| MTRDEP   | Customer deposit interest accrual & refund eligibility               |
| MTRBILL  | Bill image production, statement print extract                       |
| MTRPAY   | Lockbox / EFT payment cash application                               |
| MTRGL    | GL hand-off, unbilled revenue accrual, write-off                     |
| MTRUTIL  | Shared date / rounding / overpunch helpers                           |

Cycle
-----

The 21-day billing cycle is partitioned into 21 routes. Each route runs
nightly through the JCL driver MTRBILL. Read-to-bill window is calendar-
day inclusive on both endpoints, prorated against the tariff days in the
service agreement.

GL hand-off is delivered to the corporate ledger as a balanced 1090/2090
journal feed (PUC chart-of-accounts, FERC Form 1).

Files
-----

  CUSTMSTR  VSAM KSDS  customer / service agreement master
  METRMSTR  VSAM KSDS  meter master & multipliers
  RATESCHD  VSAM KSDS  tariff schedule (effective-dated)
  READTXN   QSAM       meter read transactions (AMI MDM extract)
  BILLHIST  VSAM RRDS  bill history (24 months on-line)
  PMTHIST   VSAM ESDS  payment history
  GLFEED    QSAM       GL feed (sequential, FB 256)

Compliance
----------

  - SOX ITGC: separation of duties between rate-master maintenance and
    cycle execution; MTRGL is read-only against rate master.
  - PUC tariff filings drive RATESCHD; effective-date overlap is rejected
    by RTLOAD (not in this repo).
  - Customer deposit interest is accrued per state UCC-equivalent rules.

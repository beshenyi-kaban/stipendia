      ******************************************************************
      *  BENMAST - Beneficiary master record (Title II / Title XVI).
      *
      *  Fixed length 512 bytes, blocked.  Keyed on BEN-CLAIM-ID.
      *  Indexed by claim account number (CAN) plus BIC suffix.
      *
      *  Money fields are stored as PACKED-DECIMAL signed; rates are
      *  unsigned packed.  All dates are stored YYYYMMDD as zoned.
      ******************************************************************
       01  BEN-RECORD.
           05  BEN-CLAIM-ID.
               10  BEN-CAN              PIC 9(09).
               10  BEN-BIC              PIC X(02).
           05  BEN-SSN                  PIC 9(09).
           05  BEN-NAME.
               10  BEN-LAST             PIC X(20).
               10  BEN-FIRST            PIC X(15).
               10  BEN-MI               PIC X(01).
           05  BEN-DOB                  PIC 9(08).
           05  BEN-SEX                  PIC X(01).
           05  BEN-DOD                  PIC 9(08).
           05  BEN-ENT-DATE             PIC 9(08).
           05  BEN-PAY-STATUS           PIC X(02).
               88  PAY-CURRENT          VALUE 'C '.
               88  PAY-SUSPEND          VALUE 'S1' 'S2' 'S3'.
               88  PAY-TERMINATED       VALUE 'T1' 'T2'.
               88  PAY-LAF              VALUE 'LF'.
           05  BEN-AIME                 PIC S9(7)V99   COMP-3.
           05  BEN-PIA                  PIC S9(7)V99   COMP-3.
           05  BEN-MBA                  PIC S9(7)V99   COMP-3.
           05  BEN-WEP-FLAG             PIC X(01).
               88  WEP-APPLY            VALUE 'Y'.
           05  BEN-GPO-FLAG             PIC X(01).
               88  GPO-APPLY            VALUE 'Y'.
           05  BEN-NONCOV-PENSION       PIC S9(7)V99   COMP-3.
           05  BEN-COLA-FACTOR          PIC  9(1)V9(5) COMP-3.
           05  BEN-COLA-EFF             PIC 9(08).
           05  BEN-RETIRE-AGE-MO        PIC 9(03).
           05  BEN-FILE-AGE-MO          PIC 9(03).
           05  BEN-DRC-MONTHS           PIC 9(03).

           05  BEN-PAYMENT-METHOD       PIC X(01).
               88  PAY-DD-ACH           VALUE 'A'.
               88  PAY-CHECK            VALUE 'C'.
               88  PAY-DIRECT-EXPRESS   VALUE 'D'.
           05  BEN-RDFI-ROUTING         PIC 9(08).
           05  BEN-DDA-NUMBER           PIC X(17).
           05  BEN-ACCT-TYPE            PIC X(01).
           05  BEN-PRENOTE-DATE         PIC 9(08).

           05  BEN-MEDICARE-FLAG        PIC X(01).
           05  BEN-PARTB-PREMIUM        PIC S9(5)V99   COMP-3.
           05  BEN-IRMAA-TIER           PIC 9(01).
           05  BEN-MAGI                 PIC S9(9)V99   COMP-3.
           05  BEN-W4V-PCT              PIC 9(02).
           05  BEN-STATE-WHT-PCT        PIC 9(02)V99   COMP-3.

           05  BEN-OVERPAY-BAL          PIC S9(7)V99   COMP-3.
           05  BEN-OVERPAY-RATE         PIC 9(02)V99   COMP-3.

           05  BEN-LAST-PMT-DATE        PIC 9(08).
           05  BEN-LAST-PMT-AMT         PIC S9(7)V99   COMP-3.
           05  BEN-YTD-GROSS            PIC S9(9)V99   COMP-3.
           05  BEN-YTD-WHT              PIC S9(7)V99   COMP-3.
           05  BEN-YTD-PARTB            PIC S9(7)V99   COMP-3.
           05  BEN-YTD-REPAY            PIC S9(7)V99   COMP-3.

           05  BEN-AUX-AREA.
               10  BEN-AUX-RAW          PIC X(80).
           05  BEN-AUX-AUX REDEFINES BEN-AUX-AREA.
               10  BEN-REP-PAYEE-ID     PIC 9(09).
               10  BEN-REP-PAYEE-NAME   PIC X(35).
               10  BEN-DUAL-ENT-PCT     PIC 9(03)V99 COMP-3.
               10  FILLER               PIC X(28).

           05  BEN-AUDIT-CTR            PIC 9(05).
           05  FILLER                   PIC X(40).

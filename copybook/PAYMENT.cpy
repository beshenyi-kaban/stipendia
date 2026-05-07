      ******************************************************************
      *  PAYMENT - Payment instruction & NACHA PPD building blocks.
      *
      *  PAY-RECORD is the unit-of-work passed from STIP040 to STIP060
      *  (GL) and STIP050 (returns).  It carries either a Treasury
      *  check requisition or an ACH PPD entry detail (NACHA file
      *  format Rev. 2013).
      ******************************************************************
       01  PAY-RECORD.
           05  PAY-CYCLE-DT             PIC 9(08).
           05  PAY-EFF-DT               PIC 9(08).
           05  PAY-CLAIM-ID.
               10  PAY-CAN              PIC 9(09).
               10  PAY-BIC              PIC X(02).
           05  PAY-METHOD               PIC X(01).
           05  PAY-GROSS                PIC S9(7)V99 COMP-3.
           05  PAY-PARTB                PIC S9(5)V99 COMP-3.
           05  PAY-WHT                  PIC S9(5)V99 COMP-3.
           05  PAY-STATE-WHT            PIC S9(5)V99 COMP-3.
           05  PAY-OVERPAY-OFFSET       PIC S9(7)V99 COMP-3.
           05  PAY-OTHER-DEDUCT         PIC S9(5)V99 COMP-3.
           05  PAY-NET                  PIC S9(7)V99 COMP-3.
           05  PAY-RDFI-ROUTING         PIC 9(09).
           05  PAY-DDA                  PIC X(17).
           05  PAY-ACCT-TYPE            PIC X(01).
           05  PAY-TRACE                PIC 9(15).
           05  PAY-CHECK-SYM            PIC X(04).
           05  PAY-CHECK-SER            PIC 9(08).
           05  PAY-RETURN-CODE          PIC X(03).
           05  PAY-STATUS               PIC X(01).
               88  PAY-PENDING          VALUE 'P'.
               88  PAY-RELEASED         VALUE 'R'.
               88  PAY-RETURNED         VALUE 'X'.
               88  PAY-VOIDED           VALUE 'V'.
           05  FILLER                   PIC X(40).

      *---------------------------------------------------------------*
      *  NACHA PPD entry detail (94 bytes).  Used directly when the
      *  payment file is written; STIP040 packs from PAY-RECORD into
      *  this layout.  See Nacha 2013 Operating Rules Appendix Three.
      *---------------------------------------------------------------*
       01  NACHA-ENTRY-DETAIL.
           05  NED-RECORD-TYPE          PIC X(01) VALUE '6'.
           05  NED-TRAN-CODE            PIC 9(02).
           05  NED-RDFI-RT              PIC 9(08).
           05  NED-RDFI-CHK             PIC 9(01).
           05  NED-DFI-ACCT             PIC X(17).
           05  NED-AMOUNT               PIC 9(10).
           05  NED-INDIV-ID             PIC X(15).
           05  NED-INDIV-NAME           PIC X(22).
           05  NED-DISCR-DATA           PIC X(02).
           05  NED-ADDENDA-IND          PIC 9(01).
           05  NED-TRACE                PIC 9(15).

      *---------------------------------------------------------------*
      *  NACHA batch control / file control.  Hash totals are sum of
      *  the first 8 digits of routing on each entry detail, modulo
      *  10**10.  Block count is the number of 10-record blocks in
      *  the file (rounded up).
      *---------------------------------------------------------------*
       01  NACHA-BATCH-CTL.
           05  NBC-ENTRY-COUNT          PIC 9(06) VALUE ZERO.
           05  NBC-ENTRY-HASH           PIC 9(10) VALUE ZERO.
           05  NBC-DEBIT-TOTAL          PIC 9(12) VALUE ZERO.
           05  NBC-CREDIT-TOTAL         PIC 9(12) VALUE ZERO.

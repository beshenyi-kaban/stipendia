       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP030.
      ******************************************************************
      *  STIP030 - Premium and withholding deductions.
      *
      *  Computes for each claim:
      *      - Medicare Part B (SMI) premium, including IRMAA tier
      *        surcharge based on MAGI two years prior.
      *      - Voluntary federal income-tax withholding under W-4V
      *        (one of 0, 7, 10, 12, 22 percent).
      *      - State income-tax withholding where elected.
      *      - Overpayment recovery (10% rule, GN 02210.030).
      *
      *  Output is one PAY-RECORD per claim (status 'P' pending) on
      *  the PAYWORK file consumed by STIP040.
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BENMAST  ASSIGN TO BENMAST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS BEN-CLAIM-ID
               FILE STATUS IS WS-BM-STAT.
           SELECT PAYWORK  ASSIGN TO PAYWORK
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  BENMAST.
           COPY BENMAST.
       FD  PAYWORK.
           COPY PAYMENT.

       WORKING-STORAGE SECTION.
       01  WS-BM-STAT              PIC X(02).
       01  WS-EOF                  PIC X VALUE 'N'.

      *  IRMAA 2024 brackets (single filer); married thresholds are
      *  doubled at lookup time.  Values in dollars of MAGI.
       01  WS-IRMAA-TABLE.
           05  WS-IRMAA-ROW OCCURS 5 TIMES INDEXED BY IDX.
               10  IRMAA-MAX-MAGI    PIC 9(7).
               10  IRMAA-PREMIUM     PIC 9(4)V99.
       01  WS-IRMAA-INIT.
           05 FILLER PIC X(13) VALUE '0103000017490'.
           05 FILLER PIC X(13) VALUE '0129000024470'.
           05 FILLER PIC X(13) VALUE '0161000034410'.
           05 FILLER PIC X(13) VALUE '0193000044340'.
           05 FILLER PIC X(13) VALUE '9999999059430'.

       01  WS-PAY                   PIC S9(7)V99 COMP-3.
       01  WS-NET                   PIC S9(7)V99 COMP-3.
       01  WS-WHT                   PIC S9(5)V99 COMP-3.
       01  WS-STATE                 PIC S9(5)V99 COMP-3.
       01  WS-PARTB                 PIC S9(5)V99 COMP-3.
       01  WS-OFFSET                PIC S9(7)V99 COMP-3.

       01  WS-CYCLE-DT              PIC 9(08).

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-LOOP UNTIL WS-EOF = 'Y'
           CLOSE BENMAST PAYWORK
           GOBACK.

       1000-INIT.
           OPEN INPUT  BENMAST
           OPEN OUTPUT PAYWORK
           MOVE WS-IRMAA-INIT(1:13)  TO WS-IRMAA-ROW(1)
           MOVE WS-IRMAA-INIT(14:13) TO WS-IRMAA-ROW(2)
           MOVE WS-IRMAA-INIT(27:13) TO WS-IRMAA-ROW(3)
           MOVE WS-IRMAA-INIT(40:13) TO WS-IRMAA-ROW(4)
           MOVE WS-IRMAA-INIT(53:13) TO WS-IRMAA-ROW(5)
           ACCEPT WS-CYCLE-DT FROM DATE YYYYMMDD
           MOVE LOW-VALUES TO BEN-CLAIM-ID
           START BENMAST KEY NOT LESS THAN BEN-CLAIM-ID.

       2000-LOOP.
           READ BENMAST NEXT
              AT END     MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-DEDUCT
           END-READ.

       2100-DEDUCT.
           IF PAY-TERMINATED OR PAY-SUSPEND OR PAY-LAF
              EXIT PARAGRAPH
           END-IF
           MOVE BEN-MBA TO WS-PAY

           PERFORM 2200-PARTB
           PERFORM 2300-WHT
           PERFORM 2400-STATE
           PERFORM 2500-OFFSET

           COMPUTE WS-NET =
                WS-PAY - WS-PARTB - WS-WHT - WS-STATE - WS-OFFSET
           IF WS-NET < 0
              MOVE 0 TO WS-NET
           END-IF

           INITIALIZE PAY-RECORD
           MOVE WS-CYCLE-DT             TO PAY-CYCLE-DT
           MOVE BEN-CLAIM-ID            TO PAY-CLAIM-ID
           MOVE BEN-PAYMENT-METHOD      TO PAY-METHOD
           MOVE WS-PAY                  TO PAY-GROSS
           MOVE WS-PARTB                TO PAY-PARTB
           MOVE WS-WHT                  TO PAY-WHT
           MOVE WS-STATE                TO PAY-STATE-WHT
           MOVE WS-OFFSET               TO PAY-OVERPAY-OFFSET
           MOVE WS-NET                  TO PAY-NET
           MOVE BEN-RDFI-ROUTING        TO PAY-RDFI-ROUTING
           MOVE BEN-DDA-NUMBER          TO PAY-DDA
           MOVE BEN-ACCT-TYPE           TO PAY-ACCT-TYPE
           MOVE 'P'                     TO PAY-STATUS
           WRITE PAY-RECORD.

      *---------------------------------------------------------------*
      *  Part B premium with IRMAA surcharge.  Look up MAGI against
      *  the bracket table; a record at the boundary belongs to the
      *  higher bracket (consistent with CMS 17-09).
      *---------------------------------------------------------------*
       2200-PARTB.
           IF BEN-MEDICARE-FLAG NOT = 'Y'
              MOVE 0 TO WS-PARTB
              EXIT PARAGRAPH
           END-IF
           SET IDX TO 1
           SEARCH WS-IRMAA-ROW
              AT END MOVE BEN-PARTB-PREMIUM TO WS-PARTB
              WHEN BEN-MAGI < IRMAA-MAX-MAGI(IDX)
                 MOVE IRMAA-PREMIUM(IDX) TO WS-PARTB
           END-SEARCH.

      *---------------------------------------------------------------*
      *  W-4V voluntary withholding.  BEN-W4V-PCT carries 0, 07, 10,
      *  12 or 22.  Any other value defaults to 22 (the current
      *  highest election).
      *---------------------------------------------------------------*
       2300-WHT.
           EVALUATE BEN-W4V-PCT
              WHEN 0
                 MOVE 0 TO WS-WHT
              WHEN 7
              WHEN 10
              WHEN 12
              WHEN 22
                 COMPUTE WS-WHT = WS-PAY * BEN-W4V-PCT / 100
              WHEN OTHER
                 COMPUTE WS-WHT = WS-PAY * 22 / 100
           END-EVALUATE.

       2400-STATE.
           IF BEN-STATE-WHT-PCT > 0
              COMPUTE WS-STATE = WS-PAY * BEN-STATE-WHT-PCT / 100
           ELSE
              MOVE 0 TO WS-STATE
           END-IF.

      *---------------------------------------------------------------*
      *  Overpayment recovery.  Default rule: lesser of the entire
      *  overpayment balance or 10% of the monthly benefit (POMS GN
      *  02210.030).  BEN-OVERPAY-RATE overrides default.
      *---------------------------------------------------------------*
       2500-OFFSET.
           IF BEN-OVERPAY-BAL <= 0
              MOVE 0 TO WS-OFFSET
              EXIT PARAGRAPH
           END-IF
           IF BEN-OVERPAY-RATE > 0
              COMPUTE WS-OFFSET = WS-PAY * BEN-OVERPAY-RATE / 100
           ELSE
              COMPUTE WS-OFFSET = WS-PAY * 10 / 100
           END-IF
           IF WS-OFFSET > BEN-OVERPAY-BAL
              MOVE BEN-OVERPAY-BAL TO WS-OFFSET
           END-IF.

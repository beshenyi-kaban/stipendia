       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP040.
      ******************************************************************
      *  STIP040 - Payment generation.
      *
      *  Reads PAYWORK (one record per claim, status 'P') from STIP030
      *  and produces:
      *      - NACHAFIL : NACHA file containing PPD entry detail
      *                   records and batch / file control trailers,
      *                   for direct-deposit payments.
      *      - CHECKREQ : Treasury Disbursing Office check requisition
      *                   file for paper-check payments.
      *      - PAYRELEA : the same PAYWORK records re-emitted with
      *                   status 'R' and assigned trace numbers.
      *
      *  Reference: Nacha 2013 Operating Rules, Appendix Three;
      *  Treasury Green Book Chapter 5 for reclamation context.
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAYWORK  ASSIGN TO PAYWORK
               ORGANIZATION SEQUENTIAL.
           SELECT NACHAFIL ASSIGN TO NACHAFIL
               ORGANIZATION SEQUENTIAL.
           SELECT CHECKREQ ASSIGN TO CHECKREQ
               ORGANIZATION SEQUENTIAL.
           SELECT PAYRELEA ASSIGN TO PAYRELEA
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  PAYWORK.
           COPY PAYMENT.
       FD  NACHAFIL.
       01  NACHA-LINE              PIC X(94).
       FD  CHECKREQ.
       01  CHECK-LINE.
           05  CR-CYCLE             PIC 9(08).
           05  CR-CLAIM             PIC X(11).
           05  CR-AMT               PIC 9(09)V99.
           05  CR-NAME              PIC X(35).
           05  CR-ADDR1             PIC X(35).
           05  CR-ADDR2             PIC X(35).
           05  CR-CITY              PIC X(20).
           05  CR-STATE             PIC X(02).
           05  CR-ZIP               PIC X(10).
           05  CR-CHECK-SYM         PIC X(04).
           05  CR-CHECK-SER         PIC 9(08).
           05  FILLER               PIC X(33).
       FD  PAYRELEA.
           COPY PAYMENT.

       WORKING-STORAGE SECTION.
       01  WS-EOF                   PIC X VALUE 'N'.

       01  WS-CTRS.
           05  WS-CYCLE-NO          PIC 9(06) VALUE 0.
           05  WS-TRACE-SEQ         PIC 9(07) VALUE 0.
           05  WS-ACH-COUNT         PIC 9(09) VALUE 0.
           05  WS-CHK-COUNT         PIC 9(09) VALUE 0.
           05  WS-TOTAL-CR          PIC 9(12)V99 VALUE 0.
           05  WS-HASH              PIC 9(10) VALUE 0.
           05  WS-RT8               PIC 9(08).
           05  WS-FED-RT            PIC 9(08) VALUE 09100001.
           05  WS-NEXT-CHKSER       PIC 9(08) VALUE 1.

       01  WS-FILE-HDR.
           05  FH-REC-TYPE          PIC X(01) VALUE '1'.
           05  FH-PRIORITY          PIC 9(02) VALUE 01.
           05  FH-IMM-DEST          PIC X(10) VALUE ' 091000019'.
           05  FH-IMM-ORIGIN        PIC X(10) VALUE '1530000054'.
           05  FH-FILE-DATE         PIC 9(06).
           05  FH-FILE-TIME         PIC 9(04).
           05  FH-ID-MOD            PIC X(01) VALUE 'A'.
           05  FH-REC-SIZE          PIC 9(03) VALUE 094.
           05  FH-BLK-FACTOR        PIC 9(02) VALUE 10.
           05  FH-FORMAT-CODE       PIC X(01) VALUE '1'.
           05  FH-IMM-DEST-NAME     PIC X(23) VALUE 'FED RESV BK MINNEAP    '.
           05  FH-IMM-ORIG-NAME     PIC X(23) VALUE 'SOC SEC ADMIN          '.
           05  FH-REF-CODE          PIC X(08) VALUE 'STIPENDA'.

       01  WS-FILE-CTL.
           05  FC-REC-TYPE          PIC X(01) VALUE '9'.
           05  FC-BATCH-COUNT       PIC 9(06) VALUE 1.
           05  FC-BLOCK-COUNT       PIC 9(06) VALUE 0.
           05  FC-ENTRY-COUNT       PIC 9(08) VALUE 0.
           05  FC-ENTRY-HASH        PIC 9(10) VALUE 0.
           05  FC-DEBIT-TOTAL       PIC 9(12) VALUE 0.
           05  FC-CREDIT-TOTAL      PIC 9(12) VALUE 0.
           05  FC-FILLER            PIC X(39) VALUE SPACES.

       01  WS-CYCLE-DT              PIC 9(08).

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-LOOP UNTIL WS-EOF = 'Y'
           PERFORM 9000-TRAILERS
           CLOSE PAYWORK NACHAFIL CHECKREQ PAYRELEA
           DISPLAY 'STIP040 ACH=' WS-ACH-COUNT
                   ' CHK='        WS-CHK-COUNT.
           GOBACK.

       1000-INIT.
           OPEN INPUT  PAYWORK
           OPEN OUTPUT NACHAFIL CHECKREQ PAYRELEA
           ACCEPT WS-CYCLE-DT FROM DATE YYYYMMDD
           MOVE WS-CYCLE-DT(3:6) TO FH-FILE-DATE
           ACCEPT FH-FILE-TIME   FROM TIME
           WRITE NACHA-LINE FROM WS-FILE-HDR.

       2000-LOOP.
           READ PAYWORK INTO PAY-RECORD
              AT END     MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-DISPATCH
           END-READ.

       2100-DISPATCH.
           ADD 1 TO WS-TRACE-SEQ
           MOVE WS-FED-RT  TO WS-RT8
           STRING WS-RT8 WS-TRACE-SEQ DELIMITED BY SIZE
                  INTO PAY-TRACE
           EVALUATE PAY-METHOD
              WHEN 'A' PERFORM 2200-WRITE-ACH
              WHEN 'D' PERFORM 2200-WRITE-ACH
              WHEN 'C' PERFORM 2300-WRITE-CHECK
           END-EVALUATE
           MOVE 'R' TO PAY-STATUS
           WRITE PAY-RECORD.

      *---------------------------------------------------------------*
      *  Build a PPD entry detail.  RDFI routing carried in 8 digits
      *  (transit/ABA without check digit) per Appendix Three.  The
      *  trailing check digit is appended into NED-RDFI-CHK.
      *---------------------------------------------------------------*
       2200-WRITE-ACH.
           IF BEN-PRENOTE-DATE NOT = 0
              IF FUNCTION INTEGER-OF-DATE(WS-CYCLE-DT)
                 - FUNCTION INTEGER-OF-DATE(BEN-PRENOTE-DATE)
                 > 180
                 PERFORM 2250-PRENOTE
              END-IF
           END-IF
           MOVE '6'                  TO NED-RECORD-TYPE
           MOVE 22                   TO NED-TRAN-CODE
           MOVE PAY-RDFI-ROUTING(1:8) TO NED-RDFI-RT
           MOVE PAY-RDFI-ROUTING(9:1) TO NED-RDFI-CHK
           MOVE PAY-DDA              TO NED-DFI-ACCT
           COMPUTE NED-AMOUNT  = PAY-NET * 100
           MOVE PAY-CAN              TO NED-INDIV-ID
           MOVE BEN-LAST             TO NED-INDIV-NAME
           MOVE 0                    TO NED-ADDENDA-IND
           MOVE PAY-TRACE            TO NED-TRACE
           WRITE NACHA-LINE FROM NACHA-ENTRY-DETAIL
           ADD NED-RDFI-RT     TO WS-HASH
           ADD NED-AMOUNT      TO WS-TOTAL-CR
           ADD 1               TO WS-ACH-COUNT.

       2250-PRENOTE.
           CONTINUE.

       2300-WRITE-CHECK.
           ADD 1 TO WS-NEXT-CHKSER
           MOVE WS-CYCLE-DT      TO CR-CYCLE
           MOVE PAY-CLAIM-ID     TO CR-CLAIM
           MOVE PAY-NET          TO CR-AMT
           MOVE BEN-LAST         TO CR-NAME
           MOVE '4040'           TO CR-CHECK-SYM
           MOVE WS-NEXT-CHKSER   TO CR-CHECK-SER
           WRITE CHECK-LINE
           ADD 1 TO WS-CHK-COUNT.

       9000-TRAILERS.
           MOVE WS-ACH-COUNT     TO FC-ENTRY-COUNT
           MOVE WS-HASH          TO FC-ENTRY-HASH
           MOVE WS-TOTAL-CR      TO FC-CREDIT-TOTAL
           COMPUTE FC-BLOCK-COUNT = (WS-ACH-COUNT + 2) / 10
           WRITE NACHA-LINE FROM WS-FILE-CTL.

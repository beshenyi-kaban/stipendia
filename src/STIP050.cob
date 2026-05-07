       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP050.
      ******************************************************************
      *  STIP050 - Reclamation and ACH return processing.
      *
      *  Consumes the inbound NACHA return file (R-codes) plus
      *  Treasury reclamation notices (FS Form 133) and updates
      *  PAY-RECORD status accordingly.  Writes a suspense entry
      *  for the GL feed.
      *
      *  R-codes handled:
      *      R01  insufficient funds            (suspense, retry)
      *      R02  account closed                (terminate DD)
      *      R03  no account / unable to locate (terminate DD)
      *      R04  invalid account number        (terminate DD)
      *      R07  authorization revoked         (terminate DD)
      *      R14  representative payee deceased (special handling)
      *      R15  beneficiary deceased          (reclamation)
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT RTNFILE  ASSIGN TO RTNFILE
               ORGANIZATION SEQUENTIAL.
           SELECT BENMAST  ASSIGN TO BENMAST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS BEN-CLAIM-ID.
           SELECT SUSPFILE ASSIGN TO SUSPFILE
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  RTNFILE.
       01  RTN-REC.
           05  RTN-TRACE            PIC 9(15).
           05  RTN-CLAIM            PIC X(11).
           05  RTN-CODE             PIC X(03).
           05  RTN-AMOUNT           PIC 9(09)V99.
           05  RTN-EFF-DT           PIC 9(08).
           05  RTN-RDFI             PIC 9(09).
           05  FILLER               PIC X(40).
       FD  BENMAST.
           COPY BENMAST.
       FD  SUSPFILE.
       01  SUSP-LINE                PIC X(120).

       WORKING-STORAGE SECTION.
       01  WS-EOF                   PIC X VALUE 'N'.
       01  WS-COUNT-R               PIC 9(09) VALUE 0.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  RTNFILE
           OPEN I-O    BENMAST
           OPEN OUTPUT SUSPFILE
           PERFORM 2000-LOOP UNTIL WS-EOF = 'Y'
           CLOSE RTNFILE BENMAST SUSPFILE
           DISPLAY 'STIP050 RETURNS=' WS-COUNT-R
           GOBACK.

       2000-LOOP.
           READ RTNFILE
              AT END     MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-DISPATCH
           END-READ.

       2100-DISPATCH.
           ADD 1 TO WS-COUNT-R
           MOVE RTN-CLAIM TO BEN-CLAIM-ID
           READ BENMAST
              INVALID KEY
                 STRING 'NOMATCH ' RTN-CLAIM ' ' RTN-CODE
                        DELIMITED BY SIZE INTO SUSP-LINE
                 WRITE SUSP-LINE
                 EXIT PARAGRAPH
           END-READ
           EVALUATE RTN-CODE
              WHEN 'R01'
                 PERFORM 2200-NSF-RETRY
              WHEN 'R02'
              WHEN 'R03'
              WHEN 'R04'
              WHEN 'R07'
                 PERFORM 2300-TERMINATE-DD
              WHEN 'R14'
                 PERFORM 2400-REPAYEE-DEAD
              WHEN 'R15'
                 PERFORM 2500-BENE-DEAD
           END-EVALUATE.

       2200-NSF-RETRY.
           STRING 'NSF '   RTN-CLAIM ' ' RTN-AMOUNT
                  DELIMITED BY SIZE INTO SUSP-LINE
           WRITE SUSP-LINE.

       2300-TERMINATE-DD.
           MOVE 'C' TO BEN-PAYMENT-METHOD
           MOVE 0   TO BEN-RDFI-ROUTING
           MOVE SPACES TO BEN-DDA-NUMBER
           REWRITE BEN-RECORD
           STRING 'DDOFF ' RTN-CLAIM ' ' RTN-CODE
                  DELIMITED BY SIZE INTO SUSP-LINE
           WRITE SUSP-LINE.

       2400-REPAYEE-DEAD.
           MOVE 'S2' TO BEN-PAY-STATUS
           REWRITE BEN-RECORD.

      *---------------------------------------------------------------*
      *  R15 - beneficiary reported deceased by RDFI.  Per Treasury
      *  Green Book Ch.5 a reclamation may issue for any payment
      *  posted on or after the date of death; the 45-day limited
      *  liability window for the RDFI runs from the date the RDFI
      *  was first notified of the death.
      *---------------------------------------------------------------*
       2500-BENE-DEAD.
           MOVE 'T1' TO BEN-PAY-STATUS
           IF BEN-DOD = 0
              MOVE RTN-EFF-DT TO BEN-DOD
           END-IF
           IF FUNCTION INTEGER-OF-DATE(RTN-EFF-DT)
              - FUNCTION INTEGER-OF-DATE(BEN-LAST-PMT-DATE)
              <= 45
              STRING 'RECLAIM45 ' RTN-CLAIM ' ' RTN-AMOUNT
                     DELIMITED BY SIZE INTO SUSP-LINE
              WRITE SUSP-LINE
           END-IF
           REWRITE BEN-RECORD.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP060.
      ******************************************************************
      *  STIP060 - GL posting feed.
      *
      *  Reads PAYRELEA (released payments) and produces balanced
      *  GL journal entries against the OASI/DI benefit-expense
      *  accounts, the Part B SMI payable, federal & state withholding
      *  payable, the overpayment receivable contra and the Treasury
      *  disbursing offset.
      *
      *  Balancing rule: SUM(debits) = SUM(credits) at the journal
      *  document level.  Tolerance 0.01 absolute.
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAYRELEA ASSIGN TO PAYRELEA
               ORGANIZATION SEQUENTIAL.
           SELECT GLOUT    ASSIGN TO GLOUT
               ORGANIZATION SEQUENTIAL.
           SELECT GLPRD    ASSIGN TO GLPRD
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  PAYRELEA.
           COPY PAYMENT.
       FD  GLOUT.
           COPY GLACCT.
       FD  GLPRD.
       01  GLPRD-REC.
           05  GP-PERIOD            PIC 9(06).
           05  GP-FLAG              PIC X(01).
           05  FILLER               PIC X(73).

       WORKING-STORAGE SECTION.
       COPY GLACCT.
       01  WS-EOF                   PIC X VALUE 'N'.
       01  WS-DOC                   PIC 9(10) VALUE 0.
       01  WS-LINE                  PIC 9(04) VALUE 0.
       01  WS-PERIOD                PIC 9(06).
       01  WS-PERIOD-FLAG           PIC X(01) VALUE SPACE.
       01  WS-DR-SUM                PIC S9(13)V99 COMP-3 VALUE 0.
       01  WS-CR-SUM                PIC S9(13)V99 COMP-3 VALUE 0.
       01  WS-DIFF                  PIC S9(13)V99 COMP-3 VALUE 0.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  PAYRELEA GLPRD
           OPEN OUTPUT GLOUT
           READ GLPRD
              AT END CONTINUE
              NOT AT END
                 MOVE GP-PERIOD TO WS-PERIOD
                 MOVE GP-FLAG   TO WS-PERIOD-FLAG
           END-READ
           CLOSE GLPRD

      *    Refuse to post into a closed period.
           IF WS-PERIOD-FLAG = 'C'
              DISPLAY 'STIP060 PERIOD CLOSED ' WS-PERIOD
              GOBACK
           END-IF

           PERFORM 2000-LOOP UNTIL WS-EOF = 'Y'
           PERFORM 8000-VALIDATE
           CLOSE PAYRELEA GLOUT
           GOBACK.

       2000-LOOP.
           READ PAYRELEA
              AT END     MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-EMIT
           END-READ.

       2100-EMIT.
           ADD 1                    TO WS-DOC
           MOVE 0                   TO WS-LINE

      *    Debit benefit expense  =  PAY-GROSS.
           ADD 1                    TO WS-LINE
           MOVE GLA-OASI-BENEFIT-EXP TO GLP-ACCOUNT
           MOVE PAY-GROSS           TO GLP-AMOUNT
           MOVE 'D'                 TO GLP-DR-CR
           PERFORM 2900-WRITE-LINE

      *    Credit SMI payable     =  PAY-PARTB.
           IF PAY-PARTB > 0
              ADD 1                 TO WS-LINE
              MOVE GLA-PARTB-PAYABLE TO GLP-ACCOUNT
              MOVE PAY-PARTB        TO GLP-AMOUNT
              MOVE 'C'              TO GLP-DR-CR
              PERFORM 2900-WRITE-LINE
           END-IF

      *    Credit fed WHT payable.
           IF PAY-WHT > 0
              ADD 1                 TO WS-LINE
              MOVE GLA-FED-WHT-PAYABLE TO GLP-ACCOUNT
              MOVE PAY-WHT          TO GLP-AMOUNT
              MOVE 'C'              TO GLP-DR-CR
              PERFORM 2900-WRITE-LINE
           END-IF

      *    Credit state WHT payable.
           IF PAY-STATE-WHT > 0
              ADD 1                 TO WS-LINE
              MOVE GLA-STATE-WHT-PAYABLE TO GLP-ACCOUNT
              MOVE PAY-STATE-WHT    TO GLP-AMOUNT
              MOVE 'C'              TO GLP-DR-CR
              PERFORM 2900-WRITE-LINE
           END-IF

      *    Credit overpayment receivable for the offset (recovery).
           IF PAY-OVERPAY-OFFSET > 0
              ADD 1                 TO WS-LINE
              MOVE GLA-OVERPAY-RECEIVABLE TO GLP-ACCOUNT
              MOVE PAY-OVERPAY-OFFSET TO GLP-AMOUNT
              MOVE 'C'              TO GLP-DR-CR
              PERFORM 2900-WRITE-LINE
           END-IF

      *    Credit Treasury disbursing offset for the net cash out.
           ADD 1                    TO WS-LINE
           MOVE GLA-TREASURY-DISB   TO GLP-ACCOUNT
           MOVE PAY-NET             TO GLP-AMOUNT
           MOVE 'C'                 TO GLP-DR-CR
           PERFORM 2900-WRITE-LINE.

       2900-WRITE-LINE.
           MOVE WS-PERIOD            TO GLP-PERIOD
           MOVE WS-DOC               TO GLP-DOC-NUM
           MOVE WS-LINE              TO GLP-LINE-NUM
           MOVE 'STIP060'            TO GLP-DESCRIPTION
           MOVE PAY-CLAIM-ID         TO GLP-SOURCE-REF
           MOVE WS-PERIOD-FLAG       TO GLP-PERIOD-FLAG
           IF GLP-DR-CR = 'D'
              ADD GLP-AMOUNT TO WS-DR-SUM
           ELSE
              ADD GLP-AMOUNT TO WS-CR-SUM
           END-IF
           WRITE GL-POST-REC.

       8000-VALIDATE.
           COMPUTE WS-DIFF = WS-DR-SUM - WS-CR-SUM
           IF FUNCTION ABS(WS-DIFF) > 0.01
              DISPLAY 'STIP060 OUT OF BALANCE ' WS-DIFF
           END-IF.

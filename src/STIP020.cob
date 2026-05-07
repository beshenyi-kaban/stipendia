       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP020.
      ******************************************************************
      *  STIP020 - Annual COLA application.
      *
      *  Reads the published CPI-W ratio (3rd-quarter average vs prior
      *  3rd-quarter average) from the parameter card and applies it
      *  to MBA for all in-pay claims.  Effective date is December of
      *  the determination year; the increase is reflected in the
      *  January payment.
      *
      *  Per POMS RS 00601.120 the COLA is applied to the PIA before
      *  any reductions, then ARF/DRC are reapplied.  This program
      *  applies the COLA factor directly to BEN-MBA for performance
      *  reasons, since ARF/DRC have already been frozen at filing.
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BENMAST  ASSIGN TO BENMAST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS BEN-CLAIM-ID
               FILE STATUS IS WS-BM-STAT.
           SELECT PARMCARD ASSIGN TO PARMCARD.
           SELECT AUDLOG   ASSIGN TO AUDLOG
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  BENMAST.
           COPY BENMAST.
       FD  PARMCARD.
       01  PARM-CARD.
           05  PARM-COLA-PCT       PIC 9(02)V9(3).
           05  PARM-EFF-DATE       PIC 9(08).
           05  FILLER              PIC X(67).
       FD  AUDLOG.
           COPY AUDIT.

       WORKING-STORAGE SECTION.
       01  WS-BM-STAT              PIC X(02).
       01  WS-EOF                  PIC X VALUE 'N'.
       01  WS-COLA-FACTOR          PIC 9V9(5) COMP-3.
       01  WS-OLD-MBA              PIC S9(7)V99 COMP-3.
       01  WS-NEW-MBA              PIC S9(7)V99 COMP-3.
       01  WS-NEW-PIA              PIC S9(7)V99 COMP-3.
       01  WS-COUNT                PIC 9(09) VALUE 0.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  PARMCARD
           READ PARMCARD AT END
              DISPLAY 'STIP020 NO PARM CARD' GOBACK
           END-READ
           CLOSE PARMCARD
      *    COLA factor = 1 + (pct / 100).  Stored as factor for reuse.
           COMPUTE WS-COLA-FACTOR = 1 + (PARM-COLA-PCT / 100)

           OPEN I-O    BENMAST
           OPEN OUTPUT AUDLOG
           MOVE LOW-VALUES TO BEN-CLAIM-ID
           START BENMAST KEY NOT LESS THAN BEN-CLAIM-ID
           PERFORM 2000-APPLY UNTIL WS-EOF = 'Y'
           CLOSE BENMAST AUDLOG
           DISPLAY 'STIP020 APPLIED=' WS-COUNT
           GOBACK.

       2000-APPLY.
           READ BENMAST NEXT
              AT END  MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-PROCESS
           END-READ.

       2100-PROCESS.
      *    Skip terminated / LAF records.
           IF PAY-TERMINATED OR PAY-LAF
              EXIT PARAGRAPH
           END-IF
      *    Threshold:  no COLA if increase < 1 cent (truncation-only
      *    rule per POMS RS 00601.120 D.4).
           MOVE BEN-MBA       TO WS-OLD-MBA
           COMPUTE WS-NEW-MBA = WS-OLD-MBA * WS-COLA-FACTOR
           IF (WS-NEW-MBA - WS-OLD-MBA) < 0.01
              EXIT PARAGRAPH
           END-IF
      *    Also reapply to PIA so subsequent recomputes see the
      *    bumped baseline.
           COMPUTE WS-NEW-PIA = BEN-PIA * WS-COLA-FACTOR

           MOVE WS-NEW-MBA      TO BEN-MBA
           MOVE WS-NEW-PIA      TO BEN-PIA
           MOVE PARM-EFF-DATE   TO BEN-COLA-EFF
           MOVE WS-COLA-FACTOR  TO BEN-COLA-FACTOR
           REWRITE BEN-RECORD
           ADD 1                TO WS-COUNT

           MOVE 'STIP020'       TO AUD-PROGRAM
           MOVE BEN-CLAIM-ID    TO AUD-CLAIM-ID
           MOVE 'COLA'          TO AUD-EVENT
           MOVE WS-OLD-MBA      TO AUD-AMOUNT
           WRITE AUDIT-REC.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP070.
      ******************************************************************
      *  STIP070 - Annual SSA-1099 / SSA-1042S production.
      *
      *  Reads BENMAST after the December cycle closes and emits one
      *  1099 record per beneficiary with non-zero YTD activity.
      *
      *  IRS Pub 915 box mapping:
      *      Box 3  Gross benefits paid in the calendar year
      *      Box 4  Benefits repaid (overpayment recoveries collected)
      *      Box 5  Net benefits = Box 3 - Box 4
      *      Box 6  Voluntary federal income tax withheld
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BENMAST  ASSIGN TO BENMAST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS BEN-CLAIM-ID.
           SELECT FORMOUT  ASSIGN TO FORMOUT
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  BENMAST.
           COPY BENMAST.
       FD  FORMOUT.
       01  F1099-REC.
           05  F-TAX-YEAR           PIC 9(04).
           05  F-SSN                PIC 9(09).
           05  F-NAME               PIC X(36).
           05  F-BOX3-GROSS         PIC 9(09)V99.
           05  F-BOX4-REPAID        PIC 9(09)V99.
           05  F-BOX5-NET           PIC 9(09)V99.
           05  F-BOX6-WHT           PIC 9(07)V99.
           05  F-BOX10-MEDB         PIC 9(07)V99.
           05  F-FORM-CODE          PIC X(02).
           05  FILLER               PIC X(15).

       WORKING-STORAGE SECTION.
       01  WS-EOF                   PIC X VALUE 'N'.
       01  WS-TAX-YEAR              PIC 9(04).
       01  WS-COUNT                 PIC 9(09) VALUE 0.

       01  WS-STATE-TBL.
           05  ST-CODE  OCCURS 8 TIMES INDEXED BY SI.
               10  ST-ABBR          PIC X(02).
               10  ST-FORM          PIC X(02).
       01  WS-STATE-INIT.
           05 FILLER PIC X(4) VALUE 'CA42'.
           05 FILLER PIC X(4) VALUE 'NY42'.
           05 FILLER PIC X(4) VALUE 'TX99'.
           05 FILLER PIC X(4) VALUE 'FL99'.
           05 FILLER PIC X(4) VALUE 'IL42'.
           05 FILLER PIC X(4) VALUE 'PA42'.
           05 FILLER PIC X(4) VALUE 'OH42'.
           05 FILLER PIC X(4) VALUE 'MI42'.

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  BENMAST
           OPEN OUTPUT FORMOUT
           ACCEPT WS-TAX-YEAR FROM DATE YYYYMMDD
           SUBTRACT 1 FROM WS-TAX-YEAR
           PERFORM VARYING SI FROM 1 BY 1 UNTIL SI > 8
              MOVE WS-STATE-INIT((SI - 1) * 4 + 1:2) TO ST-ABBR(SI)
              MOVE WS-STATE-INIT((SI - 1) * 4 + 3:2) TO ST-FORM(SI)
           END-PERFORM
           MOVE LOW-VALUES TO BEN-CLAIM-ID
           START BENMAST KEY NOT LESS THAN BEN-CLAIM-ID
           PERFORM 2000-LOOP UNTIL WS-EOF = 'Y'
           DISPLAY 'STIP070 FORMS=' WS-COUNT
           CLOSE BENMAST FORMOUT
           GOBACK.

       2000-LOOP.
           READ BENMAST NEXT
              AT END     MOVE 'Y' TO WS-EOF
              NOT AT END PERFORM 2100-EMIT
           END-READ.

       2100-EMIT.
           IF BEN-YTD-GROSS = 0 AND BEN-YTD-WHT = 0
              EXIT PARAGRAPH
           END-IF
           ADD 1 TO WS-COUNT
           INITIALIZE F1099-REC
           MOVE WS-TAX-YEAR         TO F-TAX-YEAR
           MOVE BEN-SSN             TO F-SSN
           STRING BEN-FIRST DELIMITED BY '  '
                  ' '
                  BEN-LAST  DELIMITED BY '  '
                  INTO F-NAME
           MOVE BEN-YTD-GROSS       TO F-BOX3-GROSS
           MOVE BEN-YTD-REPAY       TO F-BOX4-REPAID
           COMPUTE F-BOX5-NET = BEN-YTD-GROSS - BEN-YTD-WHT
           MOVE BEN-YTD-WHT         TO F-BOX6-WHT
           MOVE BEN-YTD-PARTB       TO F-BOX10-MEDB
           MOVE 'SS'                TO F-FORM-CODE
           WRITE F1099-REC.

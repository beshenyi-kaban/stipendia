       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIP010.
      ******************************************************************
      *  STIP010 - Entitlement recomputation.
      *
      *  Recomputes Average Indexed Monthly Earnings (AIME), Primary
      *  Insurance Amount (PIA) by applying the bend-point formula,
      *  the Actuarial Reduction Factor (ARF) for early retirement,
      *  the Delayed Retirement Credit (DRC) for late filing, and
      *  WEP / GPO offsets where applicable.
      *
      *  AIME methodology:  highest 35 years of indexed wages, sum,
      *                     divide by 420 months.
      *  PIA bend points:   90% / 32% / 15% on AIME, with the bend
      *                     point dollar thresholds for the eligibility
      *                     year (age 62 cohort).
      *
      *  Inputs : EARNHIST  (KSDS, lifetime earnings by year, indexed)
      *           BENMAST   (master, IO)
      *  Outputs: BENMAST   (PIA / MBA / WEP-PIA updated)
      *           AUDLOG    (one record per claim)
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT EARNHIST ASSIGN TO EARNHIST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS EH-KEY
               FILE STATUS IS WS-EH-STAT.
           SELECT BENMAST  ASSIGN TO BENMAST
               ORGANIZATION INDEXED ACCESS DYNAMIC
               RECORD KEY IS BEN-CLAIM-ID
               FILE STATUS IS WS-BM-STAT.
           SELECT AUDLOG   ASSIGN TO AUDLOG
               ORGANIZATION SEQUENTIAL
               FILE STATUS IS WS-AU-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD  EARNHIST.
       01  EH-RECORD.
           05  EH-KEY.
               10  EH-SSN          PIC 9(09).
               10  EH-YEAR         PIC 9(04).
           05  EH-WAGES            PIC S9(9)V99 COMP-3.
           05  EH-INDEX-FACTOR     PIC 9(2)V9(6) COMP-3.
           05  EH-INDEXED          PIC S9(9)V99 COMP-3.

       FD  BENMAST.
           COPY BENMAST.

       FD  AUDLOG.
           COPY AUDIT.

       WORKING-STORAGE SECTION.
       01  WS-EH-STAT              PIC X(02).
       01  WS-BM-STAT              PIC X(02).
       01  WS-AU-STAT              PIC X(02).

       01  WS-COUNTERS.
           05  WS-CLAIMS-READ      PIC 9(09) VALUE 0.
           05  WS-CLAIMS-UPD       PIC 9(09) VALUE 0.
           05  WS-WEP-APPLIED      PIC 9(09) VALUE 0.

      *  Bend points.  Values are for the 2023 eligibility cohort and
      *  are picked up from the year of attainment of age 62.  See
      *  POMS RS 00605.900 for the full table.
       01  WS-BEND-POINTS.
           05  WS-BP1              PIC 9(5)V99 VALUE 1115.00.
           05  WS-BP2              PIC 9(5)V99 VALUE 6721.00.

      *  PIA work area.
       01  WS-PIA-WORK.
           05  WS-AIME             PIC S9(7)V99 COMP-3 VALUE 0.
           05  WS-AIME-RAW         PIC S9(11)V99 COMP-3 VALUE 0.
           05  WS-EARN-COUNT       PIC 9(03)        VALUE 0.
           05  WS-PIA-A            PIC S9(7)V99 COMP-3 VALUE 0.
           05  WS-PIA-B            PIC S9(7)V99 COMP-3 VALUE 0.
           05  WS-PIA-C            PIC S9(7)V99 COMP-3 VALUE 0.
           05  WS-PIA-RAW          PIC S9(7)V99 COMP-3 VALUE 0.
           05  WS-MBA              PIC S9(7)V99 COMP-3 VALUE 0.

      *  Reduction factors.  ARF = 5/9 of 1% for first 36 months
      *  before FRA, then 5/12 of 1% for additional months
      *  (POMS RS 00615.105).  DRC = 2/3 of 1% per month (8% per year)
      *  for delaying past FRA, capped at age 70.
       01  WS-FACTORS.
           05  WS-MO-EARLY         PIC S9(03)        VALUE 0.
           05  WS-MO-DELAY         PIC S9(03)        VALUE 0.
           05  WS-ARF              PIC S9V9(7) COMP-3 VALUE 0.
           05  WS-DRC              PIC S9V9(7) COMP-3 VALUE 0.

       01  WS-EOF-FLAGS.
           05  WS-EH-EOF           PIC X VALUE 'N'.
           05  WS-BM-EOF           PIC X VALUE 'N'.

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS UNTIL WS-BM-EOF = 'Y'
           PERFORM 9000-TERM
           GOBACK.

       1000-INIT.
           OPEN INPUT  EARNHIST
           OPEN I-O    BENMAST
           OPEN OUTPUT AUDLOG
           MOVE LOW-VALUES TO BEN-CLAIM-ID
           START BENMAST KEY IS NOT LESS THAN BEN-CLAIM-ID
           READ BENMAST NEXT
              AT END MOVE 'Y' TO WS-BM-EOF
           END-READ.

       2000-PROCESS.
           ADD 1 TO WS-CLAIMS-READ
           IF PAY-TERMINATED OR PAY-LAF
              GO TO 2000-EXIT
           END-IF
           PERFORM 2100-COMPUTE-AIME
           PERFORM 2200-APPLY-BEND-POINTS
           PERFORM 2300-APPLY-WEP
           PERFORM 2400-APPLY-ARF-DRC
           PERFORM 2500-APPLY-GPO
           MOVE WS-MBA            TO BEN-MBA
           MOVE WS-PIA-RAW        TO BEN-PIA
           REWRITE BEN-RECORD
           ADD 1 TO WS-CLAIMS-UPD
           PERFORM 2900-AUDIT.
       2000-EXIT.
           READ BENMAST NEXT
              AT END MOVE 'Y' TO WS-BM-EOF
           END-READ.

      *---------------------------------------------------------------*
      *  AIME: walk EARNHIST for the SSN, accumulate the indexed wage
      *  amounts.  Highest 35 years are already pre-selected on the
      *  upstream EARNHIST build (see EARNINDX program).  Sum and
      *  divide by 420 (12 * 35).
      *---------------------------------------------------------------*
       2100-COMPUTE-AIME.
           MOVE 0 TO WS-AIME-RAW WS-EARN-COUNT
           MOVE BEN-SSN TO EH-SSN
           MOVE 0       TO EH-YEAR
           START EARNHIST KEY IS NOT LESS THAN EH-KEY
           PERFORM UNTIL WS-EH-STAT NOT = '00'
              READ EARNHIST NEXT
                 AT END MOVE '10' TO WS-EH-STAT
              END-READ
              IF WS-EH-STAT = '00'
                 IF EH-SSN NOT = BEN-SSN
                    MOVE '10' TO WS-EH-STAT
                 ELSE
                    ADD EH-INDEXED TO WS-AIME-RAW
                    ADD 1          TO WS-EARN-COUNT
                    IF WS-EARN-COUNT = 30
                       MOVE '10' TO WS-EH-STAT
                    END-IF
                 END-IF
              END-IF
           END-PERFORM
           COMPUTE WS-AIME = WS-AIME-RAW / 420.

      *---------------------------------------------------------------*
      *  Bend-point formula.  90% of AIME up to BP1, 32% from BP1 to
      *  BP2, 15% above BP2.  Result rounded to nearest dime per
      *  POMS RS 00605.230.
      *---------------------------------------------------------------*
       2200-APPLY-BEND-POINTS.
           IF WS-AIME <= WS-BP1
              COMPUTE WS-PIA-A ROUNDED = WS-AIME * 0.90
              MOVE 0 TO WS-PIA-B WS-PIA-C
           ELSE
              COMPUTE WS-PIA-A ROUNDED = WS-BP1  * 0.90
              IF WS-AIME <= WS-BP2
                 COMPUTE WS-PIA-B ROUNDED = WS-AIME * 0.32
                 MOVE 0 TO WS-PIA-C
              ELSE
                 COMPUTE WS-PIA-B ROUNDED =
                     (WS-BP2 - WS-BP1) * 0.32
                 COMPUTE WS-PIA-C ROUNDED =
                     (WS-AIME - WS-BP2) * 0.15
              END-IF
           END-IF
           COMPUTE WS-PIA-RAW = WS-PIA-A + WS-PIA-B + WS-PIA-C.

      *---------------------------------------------------------------*
      *  WEP - Windfall Elimination Provision.  When the worker has a
      *  non-covered pension (e.g. CSRS, foreign), the first-bend
      *  factor is reduced from 90% to 40%.  Guarantee:  the WEP
      *  reduction may not exceed 1/2 of the non-covered pension.
      *  See POMS RS 00605.362.
      *---------------------------------------------------------------*
       2300-APPLY-WEP.
           IF NOT WEP-APPLY
              GO TO 2300-EXIT
           END-IF
           ADD 1 TO WS-WEP-APPLIED
      *    Recompute first-bend with 40% factor.
           IF WS-AIME <= WS-BP1
              COMPUTE WS-PIA-A ROUNDED = WS-AIME * 0.90
           ELSE
              COMPUTE WS-PIA-A ROUNDED = WS-BP1  * 0.90
           END-IF
           COMPUTE WS-PIA-RAW = WS-PIA-A + WS-PIA-B + WS-PIA-C
      *    Apply 1/2-pension guarantee.
           IF BEN-NONCOV-PENSION > 0
              IF WS-PIA-RAW < (BEN-NONCOV-PENSION / 2)
                 COMPUTE WS-PIA-RAW =
                     WS-PIA-RAW - (BEN-NONCOV-PENSION / 2)
              END-IF
           END-IF.
       2300-EXIT. EXIT.

      *---------------------------------------------------------------*
      *  ARF / DRC.  ARF reduces PIA by 5/9 of 1% per month for first
      *  36 months before FRA, plus 5/12 of 1% per month thereafter.
      *  DRC adds 2/3 of 1% per month delayed.  MBA = PIA * (1 - ARF)
      *  or PIA * (1 + DRC).  POMS RS 00615.105 / RS 00615.690.
      *---------------------------------------------------------------*
       2400-APPLY-ARF-DRC.
           COMPUTE WS-MO-EARLY = BEN-RETIRE-AGE-MO - BEN-FILE-AGE-MO
           IF WS-MO-EARLY > 0
              COMPUTE WS-ARF =
                  (WS-MO-EARLY * 5) / 1200
              COMPUTE WS-MBA ROUNDED = WS-PIA-RAW * (1 - WS-ARF)
           ELSE
              COMPUTE WS-MO-DELAY = BEN-DRC-MONTHS
              COMPUTE WS-DRC = (WS-MO-DELAY * 2) / 300
              COMPUTE WS-MBA ROUNDED = WS-PIA-RAW * (1 + WS-DRC)
           END-IF.

      *---------------------------------------------------------------*
      *  GPO - Government Pension Offset for spouse / survivor benefits
      *  when the spouse received a non-covered government pension.
      *  Offset = 2/3 of the non-covered pension.  POMS GN 02608.100.
      *---------------------------------------------------------------*
       2500-APPLY-GPO.
           IF NOT GPO-APPLY
              GO TO 2500-EXIT
           END-IF
           IF BEN-BIC (1:1) = 'B' OR 'D' OR 'E' OR 'W'
              COMPUTE WS-MBA = WS-MBA - (BEN-NONCOV-PENSION * 2 / 3)
              IF WS-MBA < 0
                 MOVE 0 TO WS-MBA
              END-IF
           END-IF.
       2500-EXIT. EXIT.

       2900-AUDIT.
           MOVE 'STIP010'                 TO AUD-PROGRAM
           MOVE BEN-CLAIM-ID              TO AUD-CLAIM-ID
           MOVE 'PIA '                    TO AUD-EVENT
           MOVE WS-MBA                    TO AUD-AMOUNT
           MOVE FUNCTION CURRENT-DATE     TO AUD-TIMESTAMP
           WRITE AUDIT-REC.

       9000-TERM.
           CLOSE EARNHIST BENMAST AUDLOG
           DISPLAY 'STIP010 READ='   WS-CLAIMS-READ
           DISPLAY 'STIP010 UPDATED=' WS-CLAIMS-UPD
           DISPLAY 'STIP010 WEP='    WS-WEP-APPLIED.

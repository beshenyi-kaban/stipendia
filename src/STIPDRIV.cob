       IDENTIFICATION DIVISION.
       PROGRAM-ID. STIPDRIV.
      ******************************************************************
      *  STIPDRIV - Cycle orchestrator.
      *
      *  Coordinates STIP010..STIP060 within a single batch run, and
      *  maintains a checkpoint record so that a restart resumes at
      *  the last successfully completed step.  The orchestrator is
      *  CALL-by-CONTENT (not LINK) so each module's WORKING-STORAGE
      *  is freshly initialized.
      *
      *  Steps:
      *      010  Entitlement recompute
      *      020  COLA  (only when PARM-COLA present)
      *      030  Deductions / withholding
      *      040  Payment generation (NACHA + Treasury check)
      *      060  GL feed
      *      050  Returns processing  (deferred until T+2 settlement)
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CHKPT    ASSIGN TO CHKPT
               ORGANIZATION SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  CHKPT.
       01  CHK-REC.
           05  CHK-CYCLE            PIC 9(06).
           05  CHK-LAST-STEP        PIC X(03).
           05  CHK-TIMESTAMP        PIC 9(14).
           05  FILLER               PIC X(57).

       WORKING-STORAGE SECTION.
       01  WS-CYCLE-NO              PIC 9(06).
       01  WS-COLA-FLAG             PIC X.
       01  WS-RC                    PIC S9(4) COMP VALUE 0.
       01  WS-LAST-STEP             PIC X(03) VALUE SPACES.

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-CHECKPOINT-READ
           IF WS-LAST-STEP < '010'
              CALL 'STIP010' RETURNING WS-RC
              IF WS-RC = 0  PERFORM 8000-CHECKPOINT-WRITE
              END-IF
           END-IF
           IF WS-COLA-FLAG = 'Y' AND WS-LAST-STEP < '020'
              CALL 'STIP020'
              MOVE '020' TO WS-LAST-STEP
              PERFORM 8000-CHECKPOINT-WRITE
           END-IF
           IF WS-LAST-STEP < '030'
              CALL 'STIP030'
              MOVE '030' TO WS-LAST-STEP
              PERFORM 8000-CHECKPOINT-WRITE
           END-IF
           IF WS-LAST-STEP < '040'
              CALL 'STIP040'
              MOVE '040' TO WS-LAST-STEP
              PERFORM 8000-CHECKPOINT-WRITE
           END-IF
           IF WS-LAST-STEP < '060'
              CALL 'STIP060'
              MOVE '060' TO WS-LAST-STEP
              PERFORM 8000-CHECKPOINT-WRITE
           END-IF
           GOBACK.

       1000-CHECKPOINT-READ.
           OPEN INPUT CHKPT
           READ CHKPT
              AT END     MOVE SPACES TO WS-LAST-STEP
              NOT AT END MOVE CHK-LAST-STEP TO WS-LAST-STEP
           END-READ
           CLOSE CHKPT.

       8000-CHECKPOINT-WRITE.
           OPEN OUTPUT CHKPT
           MOVE WS-CYCLE-NO          TO CHK-CYCLE
           MOVE WS-LAST-STEP         TO CHK-LAST-STEP
           MOVE FUNCTION CURRENT-DATE TO CHK-TIMESTAMP
           WRITE CHK-REC
           CLOSE CHKPT.

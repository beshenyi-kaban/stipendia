      ******************************************************************
      *  AUDIT - cycle audit trail record.  Written one per state
      *  change (entitlement recompute, COLA apply, payment release,
      *  return, GL post).  Append-only on AUDLOG dataset.
      ******************************************************************
       01  AUDIT-REC.
           05  AUD-TIMESTAMP            PIC 9(14).
           05  AUD-CYCLE                PIC 9(06).
           05  AUD-PROGRAM              PIC X(08).
           05  AUD-CLAIM-ID             PIC X(11).
           05  AUD-EVENT                PIC X(04).
           05  AUD-OLD-VALUE            PIC X(20).
           05  AUD-NEW-VALUE            PIC X(20).
           05  AUD-USER                 PIC X(08).
           05  AUD-REASON               PIC X(40).
           05  AUD-AMOUNT               PIC S9(7)V99 COMP-3.
           05  FILLER                   PIC X(15).

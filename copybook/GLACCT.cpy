      ******************************************************************
      *  GLACCT - GL account constants for the OASI / DI / SMI funds
      *  and Treasury disbursing offset accounts.  Posting convention
      *  is debit-positive; credits carry a negative amount.
      ******************************************************************
       01  GL-ACCOUNTS.
           05  GLA-OASI-BENEFIT-EXP     PIC X(10) VALUE '20-3100-01'.
           05  GLA-DI-BENEFIT-EXP       PIC X(10) VALUE '20-3100-02'.
           05  GLA-SSI-BENEFIT-EXP      PIC X(10) VALUE '20-3110-00'.
           05  GLA-TREASURY-DISB        PIC X(10) VALUE '20-1010-99'.
           05  GLA-PARTB-PAYABLE        PIC X(10) VALUE '20-2030-00'.
           05  GLA-FED-WHT-PAYABLE      PIC X(10) VALUE '20-2040-01'.
           05  GLA-STATE-WHT-PAYABLE    PIC X(10) VALUE '20-2040-02'.
           05  GLA-OVERPAY-RECEIVABLE   PIC X(10) VALUE '20-1300-00'.
           05  GLA-RETURNS-SUSPENSE     PIC X(10) VALUE '20-1900-99'.
           05  GLA-RECLAM-RECEIVABLE    PIC X(10) VALUE '20-1310-00'.

       01  GL-POST-REC.
           05  GLP-PERIOD               PIC 9(06).
           05  GLP-DOC-NUM              PIC 9(10).
           05  GLP-LINE-NUM             PIC 9(04).
           05  GLP-ACCOUNT              PIC X(10).
           05  GLP-COST-CTR             PIC X(06).
           05  GLP-AMOUNT               PIC S9(11)V99 COMP-3.
           05  GLP-DR-CR                PIC X(01).
           05  GLP-CURRENCY             PIC X(03) VALUE 'USD'.
           05  GLP-DESCRIPTION          PIC X(40).
           05  GLP-SOURCE-REF           PIC X(20).
           05  GLP-PERIOD-FLAG          PIC X(01).
               88  PERIOD-OPEN          VALUE 'O' SPACES.
               88  PERIOD-SOFT-CLOSE    VALUE 'S'.
               88  PERIOD-CLOSED        VALUE 'C'.

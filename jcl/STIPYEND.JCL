//STIPYEND JOB (BENPAY,RUN),'1099 PROD',CLASS=B,MSGCLASS=X
//*-----------------------------------------------------------------*
//* STIPYEND - SSA-1099 production.  Run after the December cycle
//* has been fully posted (after STIP060 of the December run).
//* FORMOUT is later split into mailable forms by the print queue.
//*-----------------------------------------------------------------*
//STIP070  EXEC PGM=STIP070
//STEPLIB  DD DISP=SHR,DSN=BENPAY.LOAD
//BENMAST  DD DISP=SHR,DSN=BENPAY.BENMAST.MASTER
//FORMOUT  DD DSN=BENPAY.SSA1099.OUT(+1),DISP=(NEW,CATLG),
//            UNIT=SYSDA,SPACE=(CYL,(50,20)),
//            DCB=(RECFM=FB,LRECL=120,BLKSIZE=12000)
//SYSOUT   DD SYSOUT=*

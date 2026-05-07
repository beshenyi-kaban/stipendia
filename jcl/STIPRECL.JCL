//STIPRECL JOB (BENPAY,RUN),'RETURNS',CLASS=A,MSGCLASS=X
//*-----------------------------------------------------------------*
//* STIPRECL - daily return / reclamation processing.
//* Reads the prior business day's NACHA return file and any FS-133
//* reclamation notices received via Connect:Direct from BPD.
//*-----------------------------------------------------------------*
//STIP050  EXEC PGM=STIP050
//STEPLIB  DD DISP=SHR,DSN=BENPAY.LOAD
//RTNFILE  DD DSN=BENPAY.NACHA.RTN(0),DISP=SHR
//BENMAST  DD DISP=SHR,DSN=BENPAY.BENMAST.MASTER
//SUSPFILE DD DSN=BENPAY.SUSPENSE(+1),DISP=(NEW,CATLG),
//            UNIT=SYSDA,SPACE=(TRK,(10,5))
//SYSOUT   DD SYSOUT=*

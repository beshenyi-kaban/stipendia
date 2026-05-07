//STIPCOLA JOB (BENPAY,RUN),'ANNUAL COLA',CLASS=A,MSGCLASS=X
//*-----------------------------------------------------------------*
//* STIPCOLA - annual COLA pre-application.  Runs once per year in
//* mid-October after the BLS publishes the 3rd-quarter CPI-W.
//* The PARMCARD member must be updated by RACF group SSACOLA.
//*-----------------------------------------------------------------*
//STIP020  EXEC PGM=STIP020
//STEPLIB  DD DISP=SHR,DSN=BENPAY.LOAD
//BENMAST  DD DISP=OLD,DSN=BENPAY.BENMAST.MASTER
//PARMCARD DD *
0320012023121
/*
//AUDLOG   DD DISP=MOD,DSN=BENPAY.AUDLOG.MASTER
//SYSOUT   DD SYSOUT=*

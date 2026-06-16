//BANCOMES JOB (BANCO,MES),'BATCH MENSAL',CLASS=A,MSGCLASS=X,
//             MSGLEVEL=(1,1),NOTIFY=&SYSUID,REGION=0M,
//             TYPRUN=SCAN
//*
//*=================================================================*
//* JOB MASTER - CICLO BATCH MENSAL SISTEMA BANCARIO                *
//*                                                                  *
//* SEQUENCIA:                                                        *
//*   1. CRTB0020 - Fechamento fatura (UC-02)                       *
//*   2. CRTB0030 - Rotativo (RN-06)                                 *
//*   3. CADB0030 - Reclassificacao de segmento (mensal)            *
//*   4. CRTB0070 - Relatorio consolidado de transacoes             *
//*                                                                  *
//* PARAMETROS:                                                       *
//*   &ANOMESREF = Ano/Mes de referencia (formato AAAAMM)           *
//*=================================================================*
//JOBLIB   DD DISP=SHR,DSN=BANCO.LOADLIB
//         DD DISP=SHR,DSN=DSN.SDSNLOAD
//         DD DISP=SHR,DSN=CEE.SCEERUN
//*
//FAT020   EXEC PGM=IKJEFT01,DYNAMNBR=20,REGION=512M,TIME=(120,0)
//STEPLIB  DD DISP=SHR,DSN=BANCO.LOADLIB
//         DD DISP=SHR,DSN=DSN.SDSNEXIT
//         DD DISP=SHR,DSN=DSN.SDSNLOAD
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  DSN SYSTEM(DB2P) RETRY(3)
  RUN PROGRAM(CRTB0020) PLAN(BANCOPLN) LIB('BANCO.LOADLIB')
  END
//PARMFAT  DD *
&ANOMESREF 15,00 50,00 09,9900
/*
//RELFAT   DD DISP=(,CATLG,DELETE),
//            DSN=BANCO.BATCH.CRTB0020.FATURAS.&ANOMESREF,
//            UNIT=SYSDA,SPACE=(CYL,(20,5),RLSE),
//            DCB=(RECFM=FB,LRECL=132,BLKSIZE=0)
//SYSOUT   DD SYSOUT=*
//*
//ROT030   EXEC PGM=IKJEFT01,COND=(8,LE,FAT020),DYNAMNBR=20,
//             REGION=256M,TIME=(60,0)
//STEPLIB  DD DISP=SHR,DSN=BANCO.LOADLIB
//         DD DISP=SHR,DSN=DSN.SDSNEXIT
//         DD DISP=SHR,DSN=DSN.SDSNLOAD
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  DSN SYSTEM(DB2P) RETRY(3)
  RUN PROGRAM(CRTB0030) PLAN(BANCOPLN) LIB('BANCO.LOADLIB')
  END
//PARMROT  DD *
&ANOMESREF 09,9900
/*
//RELROT   DD DISP=(,CATLG,DELETE),
//            DSN=BANCO.BATCH.CRTB0030.ROTATIVO.&ANOMESREF,
//            UNIT=SYSDA,SPACE=(CYL,(10,5),RLSE),
//            DCB=(RECFM=FB,LRECL=132,BLKSIZE=0)
//SYSOUT   DD SYSOUT=*
//*
//SEGS030  EXEC PGM=IKJEFT01,COND=(8,LE,ROT030),DYNAMNBR=20,
//             REGION=256M,TIME=(30,0)
//STEPLIB  DD DISP=SHR,DSN=BANCO.LOADLIB
//         DD DISP=SHR,DSN=DSN.SDSNEXIT
//         DD DISP=SHR,DSN=DSN.SDSNLOAD
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  DSN SYSTEM(DB2P) RETRY(3)
  RUN PROGRAM(CADB0030) PLAN(BANCOPLN) LIB('BANCO.LOADLIB')
  END
//PARMSEG  DD *
PF PB 10000000,00
VT PF    500000,00
/*
//RELSEG   DD DISP=(,CATLG,DELETE),
//            DSN=BANCO.BATCH.CADB0030.SEGMENTO.&ANOMESREF,
//            UNIT=SYSDA,SPACE=(CYL,(5,2),RLSE),
//            DCB=(RECFM=FB,LRECL=132,BLKSIZE=0)
//SYSOUT   DD SYSOUT=*
//*
//RELT070  EXEC PGM=IKJEFT01,COND=(8,LE,SEGS030),DYNAMNBR=20,
//             REGION=256M,TIME=(30,0)
//STEPLIB  DD DISP=SHR,DSN=BANCO.LOADLIB
//         DD DISP=SHR,DSN=DSN.SDSNEXIT
//         DD DISP=SHR,DSN=DSN.SDSNLOAD
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  DSN SYSTEM(DB2P)
  RUN PROGRAM(CRTB0070) PLAN(BANCOPLN) LIB('BANCO.LOADLIB')
  END
//PARMREL  DD *
&ANOMESREF
/*
//RELTRNS  DD DISP=(,CATLG,DELETE),
//            DSN=BANCO.BATCH.CRTB0070.TRANSAC.&ANOMESREF,
//            UNIT=SYSDA,SPACE=(CYL,(20,5),RLSE),
//            DCB=(RECFM=FB,LRECL=132,BLKSIZE=0)
//SYSOUT   DD SYSOUT=*
//*
//*=================================================================*
//* FIM DO JCL MASTER MENSAL                                        *
//*=================================================================*

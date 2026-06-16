      *----------------------------------------------------------------*
      * DCLCTACTA - DCLGEN PARA TABELA CTA_CONTA                      *
      *----------------------------------------------------------------*
           EXEC SQL DECLARE CTA_CONTA TABLE
           ( NUM_AGENCIA      DECIMAL(4,  0)  NOT NULL,
             NUM_CONTA        DECIMAL(10, 0)  NOT NULL,
             NUM_CLIENTE      DECIMAL(11, 0)  NOT NULL,
             TIP_CONTA        CHAR(2)         NOT NULL,
             VAL_SALDO        DECIMAL(15, 2)  NOT NULL,
             VAL_LIMITE       DECIMAL(15, 2)  NOT NULL,
             VAL_LIMITE_DISP  DECIMAL(15, 2)  NOT NULL,
             IND_SITUACAO     CHAR(1)         NOT NULL,
             DAT_ABERTURA     DATE            NOT NULL,
             DAT_ENCERRAMENTO DATE,
             DAT_ATUALIZACAO  TIMESTAMP       NOT NULL
           ) END-EXEC.

       01 DCLCTA-CONTA.
           10 NUM-AGENCIA         PIC S9(4)     COMP-3.
           10 NUM-CONTA           PIC S9(10)    COMP-3.
           10 NUM-CLIENTE         PIC S9(11)    COMP-3.
           10 TIP-CONTA           PIC X(2).
               88 CONTA-CORRENTE             VALUE 'CC'.
               88 CONTA-POUPANCA             VALUE 'PP'.
               88 CONTA-SALARIO              VALUE 'SA'.
           10 VAL-SALDO           PIC S9(13)V99 COMP-3.
           10 VAL-LIMITE          PIC S9(13)V99 COMP-3.
           10 VAL-LIMITE-DISP     PIC S9(13)V99 COMP-3.
           10 IND-SITUACAO        PIC X(1).
               88 CONTA-ATIVA                VALUE 'A'.
               88 CONTA-BLOQUEADA            VALUE 'B'.
               88 CONTA-ENCERRADA            VALUE 'E'.
           10 DAT-ABERTURA        PIC X(10).
           10 DAT-ENCERRAMENTO    PIC X(10).
           10 DAT-ATUALIZACAO     PIC X(26).

       01 DCLCTA-CONTA-IND.
           10 IND-NULL-ENCERRAMENTO PIC S9(4)   COMP VALUE 0.

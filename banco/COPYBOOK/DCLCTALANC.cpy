      *----------------------------------------------------------------*
      * DCLCTALANC - DCLGEN PARA TABELA CTA_LANCAMENTO                *
      *----------------------------------------------------------------*
           EXEC SQL DECLARE CTA_LANCAMENTO TABLE
           ( NUM_AGENCIA      DECIMAL(4,  0)  NOT NULL,
             NUM_CONTA        DECIMAL(10, 0)  NOT NULL,
             DAT_MOVIMENTO    DATE            NOT NULL,
             SEQ_LANCAMENTO   DECIMAL(9,  0)  NOT NULL,
             COD_HISTORICO    DECIMAL(4,  0)  NOT NULL,
             IND_DEB_CRED     CHAR(1)         NOT NULL,
             VAL_LANCAMENTO   DECIMAL(15, 2)  NOT NULL,
             VAL_SALDO_APOS   DECIMAL(15, 2)  NOT NULL,
             DSC_COMPLEMENTO  VARCHAR(40),
             TS_LANCAMENTO    TIMESTAMP       NOT NULL
           ) END-EXEC.

       01 DCLCTA-LANCAMENTO.
           10 NUM-AGENCIA         PIC S9(4)     COMP-3.
           10 NUM-CONTA           PIC S9(10)    COMP-3.
           10 DAT-MOVIMENTO       PIC X(10).
           10 SEQ-LANCAMENTO      PIC S9(9)     COMP-3.
           10 COD-HISTORICO       PIC S9(4)     COMP-3.
           10 IND-DEB-CRED        PIC X(1).
               88 LANCAMENTO-DEBITO          VALUE 'D'.
               88 LANCAMENTO-CREDITO         VALUE 'C'.
           10 VAL-LANCAMENTO      PIC S9(13)V99 COMP-3.
           10 VAL-SALDO-APOS      PIC S9(13)V99 COMP-3.
           10 DSC-COMPLEMENTO     PIC X(40).
           10 TS-LANCAMENTO       PIC X(26).

       01 DCLCTA-LANCAMENTO-IND.
           10 IND-NULL-COMPLEMENTO PIC S9(4) COMP VALUE 0.

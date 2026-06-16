      *----------------------------------------------------------------*
      * DCLCRTFAT - DCLGEN PARA TABELA CRT_FATURA                     *
      *----------------------------------------------------------------*
           EXEC SQL DECLARE CRT_FATURA TABLE
           ( NUM_CARTAO        DECIMAL(16, 0)  NOT NULL,
             ANO_MES_REF       DECIMAL(6,  0)  NOT NULL,
             VAL_TOTAL_FATURA  DECIMAL(15, 2)  NOT NULL,
             VAL_PAGAMENTO_MIN DECIMAL(15, 2)  NOT NULL,
             DAT_VENCIMENTO    DATE            NOT NULL,
             VAL_PAGO          DECIMAL(15, 2)  NOT NULL,
             VAL_ROTATIVO      DECIMAL(15, 2)  NOT NULL,
             PCT_ROTATIVO      DECIMAL(7,  4)  NOT NULL,
             IND_SITUACAO      CHAR(1)         NOT NULL,
             DAT_FECHAMENTO    DATE
           ) END-EXEC.

       01 DCLCRT-FATURA.
           10 NUM-CARTAO          PIC S9(16)    COMP-3.
           10 ANO-MES-REF         PIC S9(6)     COMP-3.
           10 VAL-TOTAL-FATURA    PIC S9(13)V99 COMP-3.
           10 VAL-PAGAMENTO-MIN   PIC S9(13)V99 COMP-3.
           10 DAT-VENCIMENTO      PIC X(10).
           10 VAL-PAGO            PIC S9(13)V99 COMP-3.
           10 VAL-ROTATIVO        PIC S9(13)V99 COMP-3.
           10 PCT-ROTATIVO        PIC S9(5)V9999 COMP-3.
           10 IND-SITUACAO        PIC X(1).
               88 FATURA-ABERTA              VALUE 'A'.
               88 FATURA-FECHADA             VALUE 'F'.
               88 FATURA-PAGA                VALUE 'P'.
           10 DAT-FECHAMENTO      PIC X(10).

       01 DCLCRT-FATURA-IND.
           10 IND-NULL-FECHAMENTO PIC S9(4) COMP VALUE 0.

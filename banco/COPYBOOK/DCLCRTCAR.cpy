      *----------------------------------------------------------------*
      * DCLCRTCAR - DCLGEN PARA TABELA CRT_CARTAO                     *
      *----------------------------------------------------------------*
           EXEC SQL DECLARE CRT_CARTAO TABLE
           ( NUM_CARTAO       DECIMAL(16, 0)  NOT NULL,
             NUM_CLIENTE      DECIMAL(11, 0)  NOT NULL,
             DAT_EMISSAO      DATE            NOT NULL,
             DAT_VALIDADE     DATE            NOT NULL,
             VAL_LIMITE       DECIMAL(15, 2)  NOT NULL,
             VAL_LIMITE_DISP  DECIMAL(15, 2)  NOT NULL,
             IND_SITUACAO     CHAR(1)         NOT NULL,
             DAT_CANCELAMENTO DATE,
             COD_BANDEIRA     CHAR(3)         NOT NULL,
             DIA_VENCIMENTO   DECIMAL(2,  0)  NOT NULL
           ) END-EXEC.

       01 DCLCRT-CARTAO.
           10 NUM-CARTAO          PIC S9(16)    COMP-3.
           10 NUM-CLIENTE         PIC S9(11)    COMP-3.
           10 DAT-EMISSAO         PIC X(10).
           10 DAT-VALIDADE        PIC X(10).
           10 VAL-LIMITE          PIC S9(13)V99 COMP-3.
           10 VAL-LIMITE-DISP     PIC S9(13)V99 COMP-3.
           10 IND-SITUACAO        PIC X(1).
               88 CARTAO-ATIVO               VALUE 'A'.
               88 CARTAO-BLOQUEADO           VALUE 'B'.
               88 CARTAO-CANCELADO           VALUE 'C'.
           10 DAT-CANCELAMENTO    PIC X(10).
           10 COD-BANDEIRA        PIC X(3).
           10 DIA-VENCIMENTO      PIC S9(2)     COMP-3.

       01 DCLCRT-CARTAO-IND.
           10 IND-NULL-CANCELAMENTO PIC S9(4) COMP VALUE 0.

      *----------------------------------------------------------------*
      * DCLCADCLI - DCLGEN PARA TABELA CAD_CLIENTE                    *
      *----------------------------------------------------------------*
           EXEC SQL DECLARE CAD_CLIENTE TABLE
           ( NUM_CLIENTE      DECIMAL(11, 0)  NOT NULL,
             TIP_PESSOA       CHAR(1)         NOT NULL,
             NUM_CPF_CNPJ     DECIMAL(14, 0)  NOT NULL,
             NOM_CLIENTE      VARCHAR(60)     NOT NULL,
             DAT_NASCIMENTO   DATE,
             COD_SEGMENTO     CHAR(2)         NOT NULL,
             IND_SITUACAO     CHAR(1)         NOT NULL,
             DAT_CADASTRO     TIMESTAMP       NOT NULL,
             DAT_ATUALIZACAO  TIMESTAMP       NOT NULL
           ) END-EXEC.

       01 DCLCAD-CLIENTE.
           10 NUM-CLIENTE         PIC S9(11)    COMP-3.
           10 TIP-PESSOA          PIC X(1).
               88 TIP-PESSOA-FISICA          VALUE 'F'.
               88 TIP-PESSOA-JURIDICA        VALUE 'J'.
           10 NUM-CPF-CNPJ        PIC S9(14)    COMP-3.
           10 NOM-CLIENTE         PIC X(60).
           10 DAT-NASCIMENTO      PIC X(10).
           10 COD-SEGMENTO        PIC X(2).
           10 IND-SITUACAO        PIC X(1).
               88 CLI-ATIVO                  VALUE 'A'.
               88 CLI-BLOQUEADO              VALUE 'B'.
               88 CLI-ENCERRADO              VALUE 'E'.
           10 DAT-CADASTRO        PIC X(26).
           10 DAT-ATUALIZACAO     PIC X(26).

      * Indicadores de nulo
       01 DCLCAD-CLIENTE-IND.
           10 IND-NULL-NASCIMENTO PIC S9(4) COMP VALUE 0.

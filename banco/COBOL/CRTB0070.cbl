      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0070                                            *
      * DESCRICAO: RELATORIO DE TRANSACOES DE CARTAO                  *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Baixa                                            *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0070.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMREL  ASSIGN TO PARMREL
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.
           SELECT RELTRNS  ASSIGN TO RELTRNS
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD PARMREL
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMREL.
           05 FS-PR-ANO-MES       PIC 9(6).
           05 FILLER              PIC X(74).

       FD RELTRNS
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELTRNS              PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-ANO-MES              PIC S9(6)  COMP-3.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-LINHAS            PIC 9(9) VALUE 0.

       01 WS-CARTAO               PIC S9(16) COMP-3.
       01 WS-DATA                 PIC X(10).
       01 WS-SEQ                  PIC S9(9)  COMP-3.
       01 WS-TIPO                 PIC X(2).
       01 WS-VALOR                PIC S9(13)V99 COMP-3.
       01 WS-ESTAB                PIC X(40).
       01 WS-ESTORNO              PIC X(1).

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CARTAO        PIC 9(16).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-DATA          PIC X(10).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-TIPO          PIC X(2).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-VALOR         PIC ZZZ.ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-ESTAB         PIC X(40).
           05 FILLER              PIC X(1)  VALUE ' '.
           05 WS-RL-EST           PIC X(1).
           05 FILLER              PIC X(9).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-TRNS CURSOR FOR
               SELECT NUM_CARTAO, DAT_TRANSACAO, SEQ_TRANSACAO,
                      TIP_TRANSACAO, VAL_TRANSACAO,
                      DSC_ESTABELECIMENTO, IND_ESTORNO
               FROM   CRT_TRANSACAO
               WHERE  ANO_MES_REF = :WS-ANO-MES
               ORDER  BY NUM_CARTAO, DAT_TRANSACAO, SEQ_TRANSACAO
               WITH UR
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0070 - INICIO RELATORIO TRANSACOES'
           OPEN INPUT  PARMREL
           OPEN OUTPUT RELTRNS
           READ PARMREL
           MOVE FS-PR-ANO-MES TO WS-ANO-MES
           CLOSE PARMREL
           EXEC SQL OPEN CUR-TRNS END-EXEC
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-TRNS
                   INTO :WS-CARTAO, :WS-DATA, :WS-SEQ,
                        :WS-TIPO, :WS-VALOR, :WS-ESTAB, :WS-ESTORNO
               END-EXEC
               IF SQLCODE = 0
                   MOVE WS-CARTAO  TO WS-RL-CARTAO
                   MOVE WS-DATA    TO WS-RL-DATA
                   MOVE WS-TIPO    TO WS-RL-TIPO
                   MOVE WS-VALOR   TO WS-RL-VALOR
                   MOVE WS-ESTAB   TO WS-RL-ESTAB
                   MOVE WS-ESTORNO TO WS-RL-EST
                   WRITE FS-RELTRNS FROM WS-REL-LINHA
                   ADD 1 TO WS-CT-LINHAS
               END-IF
           END-PERFORM
           EXEC SQL CLOSE CUR-TRNS END-EXEC
           CLOSE RELTRNS
           DISPLAY 'CRTB0070 - FIM LINHAS=' WS-CT-LINHAS
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       END PROGRAM CRTB0070.

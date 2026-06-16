      *----------------------------------------------------------------*
      * PROGRAMA : CORB0010                                            *
      * DESCRICAO: CARGA E MANUTENCAO DE TABELAS DE DOMINIO           *
      * MODULO   : COR - Corporativo                                   *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Baixa                                            *
      *                                                                *
      * ENTRADAS : MOVDOM   - Arquivo de movimentacao de dominios      *
      *              Layout: TIP-TABELA(10) OPERACAO(1) CHAVE(10)     *
      *                      DESCRICAO(40) ATRIB1(20)                 *
      * SAIDAS   : UPDATE/INSERT em tabelas de dominio                 *
      *            RELDOM   - Relatorio de alteracoes                  *
      *                                                                *
      * TABELAS  : CAD_SEGMENTO / CTA_HISTORICO                       *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CORB0010.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVDOM  ASSIGN TO MOVDOM
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-MOV.
           SELECT RELDOM  ASSIGN TO RELDOM
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVDOM
           RECORDING MODE F
           RECORD CONTAINS 82 CHARACTERS.
       01 FS-MOVDOM.
           05 FS-DM-TABELA        PIC X(10).
           05 FS-DM-OPER          PIC X(1).
               88 DM-INCLUSAO               VALUE 'I'.
               88 DM-ALTERACAO              VALUE 'A'.
               88 DM-EXCLUSAO               VALUE 'E'.
           05 FS-DM-CHAVE         PIC X(10).
           05 FS-DM-DESCRICAO     PIC X(40).
           05 FS-DM-ATRIB1        PIC X(20).
           05 FILLER              PIC X(1).

       FD RELDOM
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELDOM               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-MOV               PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-FIM                  PIC X(1) VALUE 'N'.
           88 FIM-MOV                       VALUE 'S'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-LIDOS             PIC 9(9) VALUE 0.
       01 WS-CT-OK                PIC 9(9) VALUE 0.
       01 WS-CT-REJ               PIC 9(9) VALUE 0.

       01 WS-COD-SEG              PIC X(2).
       01 WS-COD-HIST             PIC S9(4) COMP-3.
       01 WS-PCT-TAXA             PIC S9(5)V9999 COMP-3.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CORB0010 - INICIO CARGA DOMINIOS'
           OPEN INPUT MOVDOM
           OPEN OUTPUT RELDOM
           READ MOVDOM AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOV
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVDOM
           CLOSE RELDOM
           DISPLAY 'CORB0010 - FIM LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           EVALUATE FS-DM-TABELA
               WHEN 'CAD_SEGMNT'
                   PERFORM 2100-MANTER-SEGMENTO
               WHEN 'CTA_HISTRC'
                   PERFORM 2200-MANTER-HISTORICO
               WHEN OTHER
                   DISPLAY 'TABELA DESCONHECIDA: ' FS-DM-TABELA
                   ADD 1 TO WS-CT-REJ
           END-EVALUATE
           READ MOVDOM AT END MOVE 'S' TO WS-FIM END-READ.

       2100-MANTER-SEGMENTO.
           MOVE FS-DM-CHAVE(1:2) TO WS-COD-SEG
           EVALUATE TRUE
               WHEN DM-INCLUSAO
                   EXEC SQL
                       INSERT INTO CAD_SEGMENTO
                           (COD_SEGMENTO, DSC_SEGMENTO, IND_ATIVO)
                       VALUES (:WS-COD-SEG, :FS-DM-DESCRICAO, 'S')
                   END-EXEC
               WHEN DM-ALTERACAO
                   EXEC SQL
                       UPDATE CAD_SEGMENTO
                       SET DSC_SEGMENTO = :FS-DM-DESCRICAO
                       WHERE COD_SEGMENTO = :WS-COD-SEG
                   END-EXEC
               WHEN DM-EXCLUSAO
                   EXEC SQL
                       UPDATE CAD_SEGMENTO
                       SET IND_ATIVO = 'N'
                       WHERE COD_SEGMENTO = :WS-COD-SEG
                   END-EXEC
           END-EVALUATE
           IF SQLCODE = 0 OR SQLCODE = 100
               ADD 1 TO WS-CT-OK
           ELSE
               ADD 1 TO WS-CT-REJ
               IF WS-RETORNO < 8 THEN MOVE 8 TO WS-RETORNO
           END-IF.

       2200-MANTER-HISTORICO.
           MOVE FS-DM-CHAVE(1:4) TO WS-COD-HIST
           EVALUATE TRUE
               WHEN DM-INCLUSAO
                   EXEC SQL
                       INSERT INTO CTA_HISTORICO
                           (COD_HISTORICO, DSC_HISTORICO,
                            IND_DEB_CRED, IND_ATIVO)
                       VALUES (:WS-COD-HIST, :FS-DM-DESCRICAO,
                               :FS-DM-ATRIB1, 'S')
                   END-EXEC
               WHEN DM-ALTERACAO
                   EXEC SQL
                       UPDATE CTA_HISTORICO
                       SET DSC_HISTORICO = :FS-DM-DESCRICAO
                       WHERE COD_HISTORICO = :WS-COD-HIST
                   END-EXEC
               WHEN DM-EXCLUSAO
                   EXEC SQL
                       UPDATE CTA_HISTORICO
                       SET IND_ATIVO = 'N'
                       WHERE COD_HISTORICO = :WS-COD-HIST
                   END-EXEC
           END-EVALUATE
           IF SQLCODE = 0 OR SQLCODE = 100
               ADD 1 TO WS-CT-OK
           ELSE
               ADD 1 TO WS-CT-REJ
               IF WS-RETORNO < 8 THEN MOVE 8 TO WS-RETORNO
           END-IF.

       END PROGRAM CORB0010.

      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0070                                            *
      * DESCRICAO: LANCAMENTO DE ENCARGOS/ACRESCIMOS FINANCEIROS      *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * ENTRADAS : MOVENC   - Arquivo de encargos a lancar             *
      *              Layout: NUM-AGENCIA(4) NUM-CONTA(10)             *
      *                      COD-HISTORICO(4) VAL-ENCARGO(15,2)      *
      *                      DSC-COMPLEMENTO(40)                      *
      * SAIDAS   : INSERT em CTA_LANCAMENTO                            *
      *            UPDATE em CTA_CONTA (saldo)                         *
      *            RELENC   - Relatorio de encargos lancados           *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0070.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVENC  ASSIGN TO MOVENC
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-MOV.
           SELECT RELENC  ASSIGN TO RELENC
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVENC
           RECORDING MODE F
           RECORD CONTAINS 73 CHARACTERS.
       01 FS-MOVENC.
           05 FS-EN-AGENCIA       PIC 9(4).
           05 FS-EN-CONTA         PIC 9(10).
           05 FS-EN-DATA-REF      PIC X(10).
           05 FS-EN-COD-HIST      PIC 9(4).
           05 FS-EN-VALOR         PIC 9(13)V99.
           05 FS-EN-COMPLEMENTO   PIC X(40).
           05 FILLER              PIC X(2).

       FD RELENC
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELENC               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-MOV               PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-FIM                  PIC X(1) VALUE 'N'.
           88 FIM-MOV                       VALUE 'S'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-LIDOS             PIC 9(9) VALUE 0.
       01 WS-CT-OK                PIC 9(9) VALUE 0.
       01 WS-CT-REJ               PIC 9(9) VALUE 0.
       01 WS-CT-COMMIT            PIC 9(5) VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 500.
       01 WS-SEQ-LANC             PIC S9(9) COMP-3.
       01 WS-AGENCIA              PIC S9(4) COMP-3.
       01 WS-CONTA                PIC S9(10) COMP-3.
       01 WS-SALDO-ATU            PIC S9(13)V99 COMP-3.
       01 WS-NOVO-SALDO           PIC S9(13)V99 COMP-3.
       01 WS-COD-HIST             PIC S9(4) COMP-3.
       01 WS-IND-DC               PIC X(1).
       01 WS-SITUACAO             PIC X(1).
       01 WS-MOTIVO               PIC X(60) VALUE SPACES.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CTAB0070 - INICIO LANCAMENTO ENCARGOS'
           OPEN INPUT MOVENC
           OPEN OUTPUT RELENC
           READ MOVENC AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOV
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVENC
           CLOSE RELENC
           DISPLAY 'CTAB0070 - FIM LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
           MOVE FS-EN-AGENCIA TO WS-AGENCIA
           MOVE FS-EN-CONTA   TO WS-CONTA
           MOVE FS-EN-COD-HIST TO WS-COD-HIST
      *-- Buscar conta e historico
           EXEC SQL
               SELECT C.VAL_SALDO, C.IND_SITUACAO, H.IND_DEB_CRED
               INTO  :WS-SALDO-ATU, :WS-SITUACAO, :WS-IND-DC
               FROM  CTA_CONTA   C
               JOIN  CTA_HISTORICO H ON H.COD_HISTORICO = :WS-COD-HIST
               WHERE C.NUM_AGENCIA = :WS-AGENCIA
               AND   C.NUM_CONTA   = :WS-CONTA
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               MOVE 'CONTA OU HISTORICO INVALIDO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           IF WS-SITUACAO NOT = 'A' AND WS-SITUACAO NOT = 'B'
               MOVE 'CONTA ENCERRADA' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           IF WS-IND-DC = 'D'
               COMPUTE WS-NOVO-SALDO = WS-SALDO-ATU - FS-EN-VALOR
           ELSE
               COMPUTE WS-NOVO-SALDO = WS-SALDO-ATU + FS-EN-VALOR
           END-IF
      *-- Obter sequencial
           EXEC SQL
               SELECT COALESCE(MAX(SEQ_LANCAMENTO), 0) + 1
               INTO  :WS-SEQ-LANC
               FROM  CTA_LANCAMENTO
               WHERE NUM_AGENCIA   = :WS-AGENCIA
               AND   NUM_CONTA     = :WS-CONTA
               AND   DAT_MOVIMENTO = :FS-EN-DATA-REF
           END-EXEC
      *-- Gravar lancamento
           EXEC SQL
               INSERT INTO CTA_LANCAMENTO
                   (NUM_AGENCIA, NUM_CONTA, DAT_MOVIMENTO,
                    SEQ_LANCAMENTO, COD_HISTORICO, IND_DEB_CRED,
                    VAL_LANCAMENTO, VAL_SALDO_APOS, DSC_COMPLEMENTO,
                    TS_LANCAMENTO)
               VALUES
                   (:WS-AGENCIA, :WS-CONTA, :FS-EN-DATA-REF,
                    :WS-SEQ-LANC, :WS-COD-HIST, :WS-IND-DC,
                    :FS-EN-VALOR, :WS-NOVO-SALDO, :FS-EN-COMPLEMENTO,
                    CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'ERRO INSERT LANCAMENTO ENCARGO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- Atualizar saldo
           EXEC SQL
               UPDATE CTA_CONTA
               SET    VAL_SALDO       = :WS-NOVO-SALDO,
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE  NUM_AGENCIA    = :WS-AGENCIA
               AND    NUM_CONTA      = :WS-CONTA
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               MOVE 'ERRO UPDATE SALDO ENCARGO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVENC AT END MOVE 'S' TO WS-FIM END-READ.

       2900-REJEITAR.
           ADD 1 TO WS-CT-REJ
           IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           WRITE FS-RELENC FROM WS-MOTIVO.

       END PROGRAM CTAB0070.

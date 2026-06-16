      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0010                                            *
      * DESCRICAO: PROCESSAMENTO DIARIO DE LANCAMENTOS                *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Alta                                             *
      *                                                                *
      * ENTRADAS : MOVTO    - Arquivo diario de movimentos (QSAM)     *
      *              Layout: NUM-AGENCIA(4) NUM-CONTA(10)             *
      *                      DAT-MOVIMENTO(10) COD-HISTORICO(4)       *
      *                      IND-DEB-CRED(1) VAL-LANCAMENTO(15,2)    *
      *                      DSC-COMPLEMENTO(40)                      *
      * SAIDAS   : RELREJ   - Arquivo de rejeitados                   *
      *            UPDATE em CTA_CONTA (saldo)                        *
      *            INSERT em CTA_LANCAMENTO                            *
      *                                                                *
      * RETORNO  : 0=OK 4=Avisos 8=Erros 12=Abend                    *
      *                                                                *
      * REGRAS   : RN-02 Debito aceito se SALDO+LIMITE >= VALOR       *
      *            RN-03 Verificar status da conta (apenas 'A')        *
      *            Commit a cada WS-LIM-COMMIT registros               *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0010.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVTO    ASSIGN TO MOVTO
                           ORGANIZATION IS SEQUENTIAL
                           ACCESS MODE IS SEQUENTIAL
                           FILE STATUS IS WS-FS-MOVTO.
           SELECT RELREJ   ASSIGN TO RELREJ
                           ORGANIZATION IS SEQUENTIAL
                           ACCESS MODE IS SEQUENTIAL
                           FILE STATUS IS WS-FS-RELREJ.

       DATA DIVISION.
       FILE SECTION.

       FD MOVTO
           RECORDING MODE F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 86 CHARACTERS.
       01 FS-MOVTO.
           05 FS-MV-AGENCIA       PIC 9(4).
           05 FS-MV-CONTA         PIC 9(10).
           05 FS-MV-DATA          PIC X(10).
           05 FS-MV-HISTORICO     PIC 9(4).
           05 FS-MV-DEB-CRED      PIC X(1).
           05 FS-MV-VALOR         PIC 9(13)V99.
           05 FS-MV-COMPLEMENTO   PIC X(40).

       FD RELREJ
           RECORDING MODE F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

       WORKING-STORAGE SECTION.

       01 WS-FILE-STATUS.
           05 WS-FS-MOVTO         PIC X(2) VALUE '00'.
           05 WS-FS-RELREJ        PIC X(2) VALUE '00'.

       01 WS-FLAGS.
           05 WS-FIM-MOVTO        PIC X(1) VALUE 'N'.
               88 FIM-MOVTO                 VALUE 'S'.
           05 WS-REJEITA          PIC X(1) VALUE 'N'.

       01 WS-CONTADORES.
           05 WS-CT-LIDOS         PIC 9(9) VALUE 0.
           05 WS-CT-APROVADOS     PIC 9(9) VALUE 0.
           05 WS-CT-REJEITADOS    PIC 9(9) VALUE 0.
           05 WS-CT-COMMIT        PIC 9(5) VALUE 0.
           05 WS-LIM-COMMIT       PIC 9(5) VALUE 1000.
           05 WS-SEQ-LANCAMENTO   PIC S9(9) COMP-3 VALUE 0.

       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-MOTIVO-REJEITO       PIC X(60) VALUE SPACES.

       01 WS-SALDO-DISPONIVEL     PIC S9(13)V99 COMP-3.
       01 WS-NOVO-SALDO           PIC S9(13)V99 COMP-3.

       01 WS-REL-LINHA.
           05 FILLER              PIC X(1)  VALUE ' '.
           05 WS-RL-AGENCIA       PIC 9(4).
           05 FILLER              PIC X(1)  VALUE '-'.
           05 WS-RL-CONTA         PIC 9(10).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-DATA          PIC X(10).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-VALOR         PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-MOTIVO        PIC X(60).
           05 FILLER              PIC X(18).

       EXEC SQL INCLUDE SQLCA      END-EXEC.
       EXEC SQL INCLUDE DCLCTACTA  END-EXEC.
       EXEC SQL INCLUDE DCLCTALANC END-EXEC.

       COPY CPYERRO.
       COPY CPYAUDIT.

       PROCEDURE DIVISION.

       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR
               UNTIL FIM-MOVTO
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CTAB0010 - INICIO PROCESSAMENTO LANCAMENTOS'
           OPEN INPUT  MOVTO
           OPEN OUTPUT RELREJ
           IF WS-FS-MOVTO NOT = '00'
               MOVE 'CTAB0010'      TO WS-ERR-PROGRAMA
               MOVE '1000-INIT'     TO WS-ERR-PARAGRAFO
               MOVE 12              TO WS-ERR-SEVERITY
               MOVE 'ERRO OPEN MOVTO' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
           END-IF
           PERFORM 1100-LER-MOVTO.

       1100-LER-MOVTO.
           READ MOVTO
               AT END MOVE 'S' TO WS-FIM-MOVTO
           END-READ.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE 'N' TO WS-REJEITA
           MOVE SPACES TO WS-MOTIVO-REJEITO
           PERFORM 2100-BUSCAR-CONTA
           IF WS-REJEITA = 'N'
               PERFORM 2200-VALIDAR-LANCAMENTO
           END-IF
           IF WS-REJEITA = 'N'
               PERFORM 2300-ATUALIZAR-SALDO
               PERFORM 2400-GRAVAR-LANCAMENTO
               ADD 1 TO WS-CT-APROVADOS
           ELSE
               ADD 1 TO WS-CT-REJEITADOS
               PERFORM 2500-GRAVAR-REJEITO
               IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               PERFORM 2900-COMMIT
           END-IF
           PERFORM 1100-LER-MOVTO.

       2100-BUSCAR-CONTA.
           MOVE FS-MV-AGENCIA TO NUM-AGENCIA
           MOVE FS-MV-CONTA   TO NUM-CONTA
           EXEC SQL
               SELECT NUM_AGENCIA, NUM_CONTA, NUM_CLIENTE,
                      TIP_CONTA, VAL_SALDO, VAL_LIMITE,
                      VAL_LIMITE_DISP, IND_SITUACAO
               INTO  :NUM-AGENCIA, :NUM-CONTA, :NUM-CLIENTE,
                     :TIP-CONTA, :VAL-SALDO, :VAL-LIMITE,
                     :VAL-LIMITE-DISP, :IND-SITUACAO
               FROM  CTA_CONTA
               WHERE NUM_AGENCIA = :NUM-AGENCIA
               AND   NUM_CONTA   = :NUM-CONTA
               WITH UR
           END-EXEC
           EVALUATE SQLCODE
               WHEN 0
                   CONTINUE
               WHEN 100
                   MOVE 'S' TO WS-REJEITA
                   MOVE 'CONTA NAO ENCONTRADA' TO WS-MOTIVO-REJEITO
               WHEN OTHER
                   MOVE 'CTAB0010'     TO WS-ERR-PROGRAMA
                   MOVE '2100-BUSCAR'  TO WS-ERR-PARAGRAFO
                   MOVE SQLCODE        TO WS-ERR-SQLCODE
                   MOVE 8              TO WS-ERR-SEVERITY
                   MOVE 'ERRO SELECT CTA_CONTA' TO WS-ERR-MENSAGEM
                   CALL 'CORS0900' USING WS-AREA-ERRO
                   MOVE 8 TO WS-RETORNO
                   MOVE 'S' TO WS-REJEITA
           END-EVALUATE.

       2200-VALIDAR-LANCAMENTO.
      *-- RN-03: Conta deve estar ativa
           IF NOT CONTA-ATIVA
               MOVE 'S' TO WS-REJEITA
               MOVE 'CONTA BLOQUEADA OU ENCERRADA' TO WS-MOTIVO-REJEITO
               GO TO 2200-EXIT
           END-IF
      *-- RN-02: Debito exige saldo + limite suficiente
           IF FS-MV-DEB-CRED = 'D'
               COMPUTE WS-SALDO-DISPONIVEL = VAL-SALDO + VAL-LIMITE-DISP
               IF WS-SALDO-DISPONIVEL < FS-MV-VALOR
                   MOVE 'S' TO WS-REJEITA
                   MOVE 'SALDO INSUFICIENTE (RN-02)' TO WS-MOTIVO-REJEITO
               END-IF
           END-IF
      *-- Valor deve ser positivo
           IF FS-MV-VALOR <= 0
               MOVE 'S' TO WS-REJEITA
               MOVE 'VALOR LANCAMENTO INVALIDO' TO WS-MOTIVO-REJEITO
           END-IF.
       2200-EXIT. EXIT.

       2300-ATUALIZAR-SALDO.
           IF FS-MV-DEB-CRED = 'D'
               COMPUTE WS-NOVO-SALDO = VAL-SALDO - FS-MV-VALOR
           ELSE
               COMPUTE WS-NOVO-SALDO = VAL-SALDO + FS-MV-VALOR
           END-IF
           EXEC SQL
               UPDATE CTA_CONTA
               SET    VAL_SALDO       = :WS-NOVO-SALDO,
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE  NUM_AGENCIA    = :NUM-AGENCIA
               AND    NUM_CONTA      = :NUM-CONTA
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0010'       TO WS-ERR-PROGRAMA
               MOVE '2300-ATU-SALDO' TO WS-ERR-PARAGRAFO
               MOVE SQLCODE          TO WS-ERR-SQLCODE
               MOVE 8                TO WS-ERR-SEVERITY
               MOVE 'ERRO UPDATE CTA_CONTA' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
               MOVE 'S' TO WS-REJEITA
           END-IF.

       2400-GRAVAR-LANCAMENTO.
      *-- Obter proximo sequencial do dia para a conta
           EXEC SQL
               SELECT COALESCE(MAX(SEQ_LANCAMENTO), 0) + 1
               INTO  :WS-SEQ-LANCAMENTO
               FROM  CTA_LANCAMENTO
               WHERE NUM_AGENCIA  = :NUM-AGENCIA
               AND   NUM_CONTA    = :NUM-CONTA
               AND   DAT_MOVIMENTO = :FS-MV-DATA
           END-EXEC
           MOVE FS-MV-AGENCIA     TO NUM-AGENCIA
           MOVE FS-MV-CONTA       TO NUM-CONTA
           MOVE FS-MV-DATA        TO DAT-MOVIMENTO
           MOVE WS-SEQ-LANCAMENTO TO SEQ-LANCAMENTO
           MOVE FS-MV-HISTORICO   TO COD-HISTORICO
           MOVE FS-MV-DEB-CRED    TO IND-DEB-CRED
           MOVE FS-MV-VALOR       TO VAL-LANCAMENTO
           MOVE WS-NOVO-SALDO     TO VAL-SALDO-APOS
           MOVE FS-MV-COMPLEMENTO TO DSC-COMPLEMENTO
           EXEC SQL
               INSERT INTO CTA_LANCAMENTO
                   (NUM_AGENCIA, NUM_CONTA, DAT_MOVIMENTO,
                    SEQ_LANCAMENTO, COD_HISTORICO, IND_DEB_CRED,
                    VAL_LANCAMENTO, VAL_SALDO_APOS, DSC_COMPLEMENTO,
                    TS_LANCAMENTO)
               VALUES
                   (:NUM-AGENCIA, :NUM-CONTA, :DAT-MOVIMENTO,
                    :SEQ-LANCAMENTO, :COD-HISTORICO, :IND-DEB-CRED,
                    :VAL-LANCAMENTO, :VAL-SALDO-APOS,
                    :DSC-COMPLEMENTO:IND-NULL-COMPLEMENTO,
                    CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0010'     TO WS-ERR-PROGRAMA
               MOVE '2400-INSERT'  TO WS-ERR-PARAGRAFO
               MOVE SQLCODE        TO WS-ERR-SQLCODE
               MOVE 8              TO WS-ERR-SEVERITY
               MOVE 'ERRO INSERT CTA_LANCAMENTO' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2500-GRAVAR-REJEITO.
           MOVE FS-MV-AGENCIA     TO WS-RL-AGENCIA
           MOVE FS-MV-CONTA       TO WS-RL-CONTA
           MOVE FS-MV-DATA        TO WS-RL-DATA
           MOVE FS-MV-VALOR       TO WS-RL-VALOR
           MOVE WS-MOTIVO-REJEITO TO WS-RL-MOTIVO
           WRITE FS-RELREJ FROM WS-REL-LINHA.

       2900-COMMIT.
           EXEC SQL COMMIT END-EXEC
           MOVE 0 TO WS-CT-COMMIT.

       9000-FINALIZAR.
           PERFORM 2900-COMMIT
           CLOSE MOVTO
           CLOSE RELREJ
           DISPLAY 'CTAB0010 - FIM PROCESSAMENTO'
           DISPLAY 'LIDOS      : ' WS-CT-LIDOS
           DISPLAY 'APROVADOS  : ' WS-CT-APROVADOS
           DISPLAY 'REJEITADOS : ' WS-CT-REJEITADOS
           DISPLAY 'RETORNO    : ' WS-RETORNO.

       END PROGRAM CTAB0010.

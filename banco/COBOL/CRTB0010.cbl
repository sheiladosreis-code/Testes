      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0010                                            *
      * DESCRICAO: PROCESSAMENTO DE TRANSACOES DE CARTAO              *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Alta                                             *
      *                                                                *
      * ENTRADAS : MOVTRS  - Arquivo de transacoes do cartao          *
      *              Layout: NUM-CARTAO(16) DAT-TRANSACAO(10)         *
      *                      TIP-TRANSACAO(2) VAL-TRANSACAO(15,2)    *
      *                      DSC-ESTAB(40) NUM-PARCELAS(2)           *
      * SAIDAS   : INSERT em CRT_TRANSACAO                             *
      *            UPDATE em CRT_CARTAO (limite disponivel)            *
      *            RELREJ  - Transacoes rejeitadas                     *
      *                                                                *
      * REGRA    : RN-04 Limite reduzido na autorizacao                *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0010.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVTRS  ASSIGN TO MOVTRS
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-MOV.
           SELECT RELREJ  ASSIGN TO RELREJ
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVTRS
           RECORDING MODE F
           RECORD CONTAINS 75 CHARACTERS.
       01 FS-MOVTRS.
           05 FS-TR-CARTAO        PIC 9(16).
           05 FS-TR-DATA          PIC X(10).
           05 FS-TR-TIPO          PIC X(2).
               88 TR-COMPRA                 VALUE 'CO'.
               88 TR-ESTORNO                VALUE 'ES'.
           05 FS-TR-VALOR         PIC 9(13)V99.
           05 FS-TR-ESTAB         PIC X(40).
           05 FS-TR-PARCELAS      PIC 9(2).

       FD RELREJ
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-MOV               PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-FIM                  PIC X(1) VALUE 'N'.
           88 FIM-MOVTRS                    VALUE 'S'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-LIDOS             PIC 9(9) VALUE 0.
       01 WS-CT-APROV             PIC 9(9) VALUE 0.
       01 WS-CT-REJ               PIC 9(9) VALUE 0.
       01 WS-CT-COMMIT            PIC 9(5) VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 1000.
       01 WS-MOTIVO               PIC X(60) VALUE SPACES.
       01 WS-ANO-MES-REF          PIC S9(6) COMP-3.
       01 WS-SEQ-TRS              PIC S9(9) COMP-3.
       01 WS-NOVO-LIMITE-DISP     PIC S9(13)V99 COMP-3.

       01 WS-CART.
           05 WS-CART-LIMITE      PIC S9(13)V99 COMP-3.
           05 WS-CART-LIMITE-DISP PIC S9(13)V99 COMP-3.
           05 WS-CART-SITUACAO    PIC X(1).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0010 - INICIO TRANSACOES CARTAO'
           OPEN INPUT MOVTRS
           OPEN OUTPUT RELREJ
           READ MOVTRS AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOVTRS
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVTRS
           CLOSE RELREJ
           DISPLAY 'CRTB0010 - FIM LIDOS='WS-CT-LIDOS
               ' APROV='WS-CT-APROV ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
      *-- Buscar dados do cartao com lock para update
           EXEC SQL
               SELECT VAL_LIMITE, VAL_LIMITE_DISP, IND_SITUACAO
               INTO  :WS-CART-LIMITE, :WS-CART-LIMITE-DISP,
                     :WS-CART-SITUACAO
               FROM  CRT_CARTAO
               WHERE NUM_CARTAO = :FS-TR-CARTAO
               FOR UPDATE OF VAL_LIMITE_DISP
           END-EXEC
           IF SQLCODE = 100
               MOVE 'CARTAO NAO ENCONTRADO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           IF WS-CART-SITUACAO NOT = 'A'
               MOVE 'CARTAO BLOQUEADO/CANCELADO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- RN-04: Validar limite disponivel (apenas compra)
           IF TR-COMPRA
               IF WS-CART-LIMITE-DISP < FS-TR-VALOR
                   MOVE 'LIMITE INDISPONIVEL (RN-04)' TO WS-MOTIVO
                   PERFORM 2900-REJEITAR
                   GO TO 2000-FIM
               END-IF
               COMPUTE WS-NOVO-LIMITE-DISP =
                   WS-CART-LIMITE-DISP - FS-TR-VALOR
           END-IF
           IF TR-ESTORNO
               COMPUTE WS-NOVO-LIMITE-DISP =
                   WS-CART-LIMITE-DISP + FS-TR-VALOR
               IF WS-NOVO-LIMITE-DISP > WS-CART-LIMITE
                   MOVE WS-CART-LIMITE TO WS-NOVO-LIMITE-DISP
               END-IF
           END-IF
      *-- Calcular ANO-MES de referencia da fatura
           MOVE FS-TR-DATA(1:4) TO WS-ANO-MES-REF(1:4)
           MOVE FS-TR-DATA(6:2) TO WS-ANO-MES-REF(5:2)
      *-- Obter proximo sequencial
           EXEC SQL
               SELECT COALESCE(MAX(SEQ_TRANSACAO), 0) + 1
               INTO  :WS-SEQ-TRS
               FROM  CRT_TRANSACAO
               WHERE NUM_CARTAO    = :FS-TR-CARTAO
               AND   DAT_TRANSACAO = :FS-TR-DATA
           END-EXEC
      *-- Inserir transacao
           EXEC SQL
               INSERT INTO CRT_TRANSACAO
                   (NUM_CARTAO, DAT_TRANSACAO, SEQ_TRANSACAO,
                    TIP_TRANSACAO, VAL_TRANSACAO, DSC_ESTABELECIMENTO,
                    ANO_MES_REF, IND_ESTORNO, NUM_PARCELAS, TS_TRANSACAO)
               VALUES
                   (:FS-TR-CARTAO, :FS-TR-DATA, :WS-SEQ-TRS,
                    :FS-TR-TIPO, :FS-TR-VALOR, :FS-TR-ESTAB,
                    :WS-ANO-MES-REF,
                    CASE WHEN :FS-TR-TIPO = 'ES' THEN 'S' ELSE 'N' END,
                    :FS-TR-PARCELAS, CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'ERRO INSERT TRANSACAO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- Atualizar limite disponivel
           EXEC SQL
               UPDATE CRT_CARTAO
               SET   VAL_LIMITE_DISP = :WS-NOVO-LIMITE-DISP
               WHERE NUM_CARTAO      = :FS-TR-CARTAO
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-APROV
           ELSE
               MOVE 'ERRO UPDATE LIMITE' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVTRS AT END MOVE 'S' TO WS-FIM END-READ.

       2900-REJEITAR.
           ADD 1 TO WS-CT-REJ
           IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           WRITE FS-RELREJ FROM WS-MOTIVO.

       END PROGRAM CRTB0010.

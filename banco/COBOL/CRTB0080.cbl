      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0080                                            *
      * DESCRICAO: PROCESSAMENTO DE PAGAMENTO DE FATURA               *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * ENTRADAS : MOVPAGT  - Arquivo de pagamentos recebidos          *
      *              Layout: NUM-CARTAO(16) ANO-MES-REF(6)            *
      *                      VAL-PAGTO(15,2) DAT-PAGTO(10)            *
      * SAIDAS   : UPDATE em CRT_FATURA (VAL_PAGO, IND_SITUACAO)      *
      *            UPDATE em CRT_CARTAO (VAL_LIMITE_DISP - RN-04)     *
      *                                                                *
      * REGRA    : RN-04 Limite recomposto no pagamento                *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0080.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVPAGT  ASSIGN TO MOVPAGT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-MOV.
           SELECT RELREJ   ASSIGN TO RELREJ
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVPAGT
           RECORDING MODE F
           RECORD CONTAINS 47 CHARACTERS.
       01 FS-MOVPAGT.
           05 FS-PG-CARTAO        PIC 9(16).
           05 FS-PG-ANO-MES       PIC 9(6).
           05 FS-PG-VALOR         PIC 9(13)V99.
           05 FS-PG-DATA          PIC X(10).

       FD RELREJ
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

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
       01 WS-MOTIVO               PIC X(60) VALUE SPACES.

       01 WS-FAT-TOTAL            PIC S9(13)V99 COMP-3.
       01 WS-FAT-PAGO-ANT         PIC S9(13)V99 COMP-3.
       01 WS-FAT-SITUACAO         PIC X(1).
       01 WS-NOVO-PAGO            PIC S9(13)V99 COMP-3.
       01 WS-NOVA-SITUACAO        PIC X(1).
       01 WS-CART-LIM             PIC S9(13)V99 COMP-3.
       01 WS-CART-LIM-DISP        PIC S9(13)V99 COMP-3.
       01 WS-NOVO-LIM-DISP        PIC S9(13)V99 COMP-3.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0080 - INICIO PAGAMENTO FATURA'
           OPEN INPUT MOVPAGT
           OPEN OUTPUT RELREJ
           READ MOVPAGT AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOV
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVPAGT
           CLOSE RELREJ
           DISPLAY 'CRTB0080 - FIM LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
      *-- Buscar fatura
           EXEC SQL
               SELECT VAL_TOTAL_FATURA, VAL_PAGO, IND_SITUACAO
               INTO  :WS-FAT-TOTAL, :WS-FAT-PAGO-ANT, :WS-FAT-SITUACAO
               FROM  CRT_FATURA
               WHERE NUM_CARTAO  = :FS-PG-CARTAO
               AND   ANO_MES_REF = :FS-PG-ANO-MES
               FOR UPDATE OF VAL_PAGO, IND_SITUACAO
           END-EXEC
           IF SQLCODE = 100
               MOVE 'FATURA NAO ENCONTRADA' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           IF WS-FAT-SITUACAO = 'P'
               MOVE 'FATURA JA QUITADA' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- Calcular novo saldo pago
           COMPUTE WS-NOVO-PAGO = WS-FAT-PAGO-ANT + FS-PG-VALOR
           IF WS-NOVO-PAGO >= WS-FAT-TOTAL
               MOVE WS-FAT-TOTAL TO WS-NOVO-PAGO
               MOVE 'P' TO WS-NOVA-SITUACAO
           ELSE
               MOVE 'F' TO WS-NOVA-SITUACAO
           END-IF
      *-- Atualizar fatura
           EXEC SQL
               UPDATE CRT_FATURA
               SET    VAL_PAGO     = :WS-NOVO-PAGO,
                      IND_SITUACAO = :WS-NOVA-SITUACAO
               WHERE  NUM_CARTAO  = :FS-PG-CARTAO
               AND    ANO_MES_REF = :FS-PG-ANO-MES
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'ERRO UPDATE FATURA' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- RN-04: Recompor limite disponivel no pagamento
           EXEC SQL
               SELECT VAL_LIMITE, VAL_LIMITE_DISP
               INTO  :WS-CART-LIM, :WS-CART-LIM-DISP
               FROM  CRT_CARTAO
               WHERE NUM_CARTAO = :FS-PG-CARTAO
           END-EXEC
           COMPUTE WS-NOVO-LIM-DISP = WS-CART-LIM-DISP + FS-PG-VALOR
           IF WS-NOVO-LIM-DISP > WS-CART-LIM
               MOVE WS-CART-LIM TO WS-NOVO-LIM-DISP
           END-IF
           EXEC SQL
               UPDATE CRT_CARTAO
               SET    VAL_LIMITE_DISP = :WS-NOVO-LIM-DISP
               WHERE  NUM_CARTAO      = :FS-PG-CARTAO
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               MOVE 'ERRO UPDATE LIMITE DISP' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVPAGT AT END MOVE 'S' TO WS-FIM END-READ.

       2900-REJEITAR.
           ADD 1 TO WS-CT-REJ
           IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           WRITE FS-RELREJ FROM WS-MOTIVO.

       END PROGRAM CRTB0080.

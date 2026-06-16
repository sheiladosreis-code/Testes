      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0050                                            *
      * DESCRICAO: ABERTURA DE CONTAS CORRENTES                       *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0050.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVABERT ASSIGN TO MOVABERT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-MOV.
           SELECT RELREJ   ASSIGN TO RELREJ
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVABERT
           RECORDING MODE F
           RECORD CONTAINS 60 CHARACTERS.
       01 FS-MOVABERT.
           05 FS-AB-AGENCIA       PIC 9(4).
           05 FS-AB-CONTA         PIC 9(10).
           05 FS-AB-CPF-CNPJ      PIC 9(14).
           05 FS-AB-TIP-CONTA     PIC X(2).
           05 FS-AB-LIMITE        PIC 9(13)V99.
           05 FS-AB-DATA-ABERTURA PIC X(10).
           05 FILLER              PIC X(5).

       FD RELREJ
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-MOV               PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-FIM                  PIC X(1) VALUE 'N'.
           88 FIM-ARQ                       VALUE 'S'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-LIDOS             PIC 9(9) VALUE 0.
       01 WS-CT-OK                PIC 9(9) VALUE 0.
       01 WS-CT-REJ               PIC 9(9) VALUE 0.
       01 WS-CT-COMMIT            PIC 9(5) VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 200.
       01 WS-NUM-CLIENTE          PIC S9(11) COMP-3.
       01 WS-MOTIVO               PIC X(80) VALUE SPACES.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CTAB0050 - INICIO ABERTURA DE CONTAS'
           OPEN INPUT MOVABERT
           OPEN OUTPUT RELREJ
           READ MOVABERT AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-ARQ
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVABERT
           CLOSE RELREJ
           DISPLAY 'CTAB0050 - FIM - LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
      *-- Verificar se cliente existe e esta ativo
           EXEC SQL
               SELECT NUM_CLIENTE INTO :WS-NUM-CLIENTE
               FROM CAD_CLIENTE
               WHERE NUM_CPF_CNPJ = :FS-AB-CPF-CNPJ
               AND   IND_SITUACAO  = 'A'
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               MOVE 'CLIENTE NAO ATIVO/ENCONTRADO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- Verificar se conta ja existe
           EXEC SQL
               SELECT COUNT(*) INTO :WS-NUM-CLIENTE
               FROM CTA_CONTA
               WHERE NUM_AGENCIA = :FS-AB-AGENCIA
               AND   NUM_CONTA   = :FS-AB-CONTA
               WITH UR
           END-EXEC
           IF WS-NUM-CLIENTE > 0
               MOVE 'CONTA JA EXISTE' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
      *-- Inserir a conta
           EXEC SQL
               SELECT NUM_CLIENTE INTO :WS-NUM-CLIENTE
               FROM CAD_CLIENTE
               WHERE NUM_CPF_CNPJ = :FS-AB-CPF-CNPJ
               WITH UR
           END-EXEC
           EXEC SQL
               INSERT INTO CTA_CONTA
                   (NUM_AGENCIA, NUM_CONTA, NUM_CLIENTE, TIP_CONTA,
                    VAL_SALDO, VAL_LIMITE, VAL_LIMITE_DISP,
                    IND_SITUACAO, DAT_ABERTURA, DAT_ATUALIZACAO)
               VALUES
                   (:FS-AB-AGENCIA, :FS-AB-CONTA, :WS-NUM-CLIENTE,
                    :FS-AB-TIP-CONTA, 0, :FS-AB-LIMITE, :FS-AB-LIMITE,
                    'A', :FS-AB-DATA-ABERTURA, CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               MOVE 'ERRO INSERT CTA_CONTA' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVABERT AT END MOVE 'S' TO WS-FIM END-READ.

       2900-REJEITAR.
           ADD 1 TO WS-CT-REJ
           IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           WRITE FS-RELREJ FROM WS-MOTIVO.

       END PROGRAM CTAB0050.

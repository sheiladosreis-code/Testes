      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0050                                            *
      * DESCRICAO: EMISSAO DE CARTAO DE CREDITO                       *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0050.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVEMIT  ASSIGN TO MOVEMIT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-MOV.
           SELECT RELREJ   ASSIGN TO RELREJ
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVEMIT
           RECORDING MODE F
           RECORD CONTAINS 60 CHARACTERS.
       01 FS-MOVEMIT.
           05 FS-EM-CARTAO        PIC 9(16).
           05 FS-EM-CPF-CNPJ      PIC 9(14).
           05 FS-EM-LIMITE        PIC 9(13)V99.
           05 FS-EM-BANDEIRA      PIC X(3).
           05 FS-EM-DIA-VENC      PIC 9(2).
           05 FS-EM-DATA-VAL      PIC X(10).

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
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 200.
       01 WS-NUM-CLIENTE          PIC S9(11) COMP-3.
       01 WS-MOTIVO               PIC X(80) VALUE SPACES.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0050 - INICIO EMISSAO CARTAO'
           OPEN INPUT MOVEMIT
           OPEN OUTPUT RELREJ
           READ MOVEMIT AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOV
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVEMIT
           CLOSE RELREJ
           DISPLAY 'CRTB0050 - FIM LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
           EXEC SQL
               SELECT NUM_CLIENTE INTO :WS-NUM-CLIENTE
               FROM CAD_CLIENTE
               WHERE NUM_CPF_CNPJ = :FS-EM-CPF-CNPJ
               AND   IND_SITUACAO  = 'A'
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               MOVE 'CLIENTE INATIVO OU NAO EXISTE' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           EXEC SQL
               SELECT COUNT(*) INTO :WS-NUM-CLIENTE
               FROM CRT_CARTAO
               WHERE NUM_CARTAO  = :FS-EM-CARTAO
               WITH UR
           END-EXEC
           IF WS-NUM-CLIENTE > 0
               MOVE 'CARTAO JA EMITIDO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
               GO TO 2000-FIM
           END-IF
           EXEC SQL
               SELECT NUM_CLIENTE INTO :WS-NUM-CLIENTE
               FROM CAD_CLIENTE
               WHERE NUM_CPF_CNPJ = :FS-EM-CPF-CNPJ
               WITH UR
           END-EXEC
           EXEC SQL
               INSERT INTO CRT_CARTAO
                   (NUM_CARTAO, NUM_CLIENTE, DAT_EMISSAO, DAT_VALIDADE,
                    VAL_LIMITE, VAL_LIMITE_DISP, IND_SITUACAO,
                    COD_BANDEIRA, DIA_VENCIMENTO)
               VALUES
                   (:FS-EM-CARTAO, :WS-NUM-CLIENTE, CURRENT DATE,
                    :FS-EM-DATA-VAL, :FS-EM-LIMITE, :FS-EM-LIMITE,
                    'A', :FS-EM-BANDEIRA, :FS-EM-DIA-VENC)
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               MOVE 'ERRO INSERT CRT_CARTAO' TO WS-MOTIVO
               PERFORM 2900-REJEITAR
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVEMIT AT END MOVE 'S' TO WS-FIM END-READ.

       2900-REJEITAR.
           ADD 1 TO WS-CT-REJ
           IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           WRITE FS-RELREJ FROM WS-MOTIVO.

       END PROGRAM CRTB0050.

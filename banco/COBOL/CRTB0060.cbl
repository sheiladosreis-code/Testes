      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0060                                            *
      * DESCRICAO: ATUALIZACAO DE LIMITE DE CARTAO                    *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Baixa                                            *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0060.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVLIM  ASSIGN TO MOVLIM
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-MOV.
           SELECT RELREJ  ASSIGN TO RELREJ
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD MOVLIM
           RECORDING MODE F
           RECORD CONTAINS 35 CHARACTERS.
       01 FS-MOVLIM.
           05 FS-LM-CARTAO        PIC 9(16).
           05 FS-LM-NOVO-LIMITE   PIC 9(13)V99.
           05 FILLER              PIC X(4).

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
       01 WS-LIM-ATUAL            PIC S9(13)V99 COMP-3.
       01 WS-LIM-DISP-ATUAL       PIC S9(13)V99 COMP-3.
       01 WS-NOVO-LIM-DISP        PIC S9(13)V99 COMP-3.
       01 WS-DIFF-LIMITE          PIC S9(13)V99 COMP-3.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0060 - INICIO ATUALIZACAO LIMITES'
           OPEN INPUT MOVLIM
           OPEN OUTPUT RELREJ
           READ MOVLIM AT END MOVE 'S' TO WS-FIM END-READ
           PERFORM 2000-PROCESSAR UNTIL FIM-MOV
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVLIM
           CLOSE RELREJ
           DISPLAY 'CRTB0060 - FIM LIDOS='WS-CT-LIDOS
               ' OK='WS-CT-OK ' REJ='WS-CT-REJ
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
      *-- Ler limite atual para calcular o disponivel proporcional
           EXEC SQL
               SELECT VAL_LIMITE, VAL_LIMITE_DISP
               INTO  :WS-LIM-ATUAL, :WS-LIM-DISP-ATUAL
               FROM  CRT_CARTAO
               WHERE NUM_CARTAO = :FS-LM-CARTAO
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               ADD 1 TO WS-CT-REJ
               WRITE FS-RELREJ FROM 'CARTAO NAO ENCONTRADO'
               IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
               GO TO 2000-FIM
           END-IF
      *-- Calcular diferenca e propagar no disponivel
           COMPUTE WS-DIFF-LIMITE = FS-LM-NOVO-LIMITE - WS-LIM-ATUAL
           COMPUTE WS-NOVO-LIM-DISP = WS-LIM-DISP-ATUAL + WS-DIFF-LIMITE
           IF WS-NOVO-LIM-DISP < 0
               MOVE 0 TO WS-NOVO-LIM-DISP
           END-IF
           IF WS-NOVO-LIM-DISP > FS-LM-NOVO-LIMITE
               MOVE FS-LM-NOVO-LIMITE TO WS-NOVO-LIM-DISP
           END-IF
           EXEC SQL
               UPDATE CRT_CARTAO
               SET    VAL_LIMITE      = :FS-LM-NOVO-LIMITE,
                      VAL_LIMITE_DISP = :WS-NOVO-LIM-DISP
               WHERE  NUM_CARTAO     = :FS-LM-CARTAO
           END-EXEC
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               ADD 1 TO WS-CT-REJ
               WRITE FS-RELREJ FROM 'ERRO UPDATE LIMITE CARTAO'
               IF WS-RETORNO < 8 THEN MOVE 8 TO WS-RETORNO
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM.
           READ MOVLIM AT END MOVE 'S' TO WS-FIM END-READ.

       END PROGRAM CRTB0060.

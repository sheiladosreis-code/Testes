      *----------------------------------------------------------------*
      * PROGRAMA : CADB0020                                            *
      * DESCRICAO: MANUTENCAO DE ENDERECOS DE CLIENTES                *
      * MODULO   : CAD - Cadastro                                      *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Baixa                                            *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CADB0020.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVEND  ASSIGN TO MOVEND
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-MOVEND.
           SELECT RELREJ  ASSIGN TO RELREJ
                          ORGANIZATION IS SEQUENTIAL
                          FILE STATUS IS WS-FS-RELREJ.

       DATA DIVISION.
       FILE SECTION.

       FD MOVEND
           RECORDING MODE F
           RECORD CONTAINS 170 CHARACTERS.
       01 FS-MOVEND.
           05 FS-ME-OPERACAO      PIC X(1).
               88 ME-INCLUSAO               VALUE 'I'.
               88 ME-ALTERACAO              VALUE 'A'.
               88 ME-EXCLUSAO               VALUE 'E'.
           05 FS-ME-CPF-CNPJ      PIC 9(14).
           05 FS-ME-SEQ           PIC 9(3).
           05 FS-ME-TIPO          PIC X(2).
           05 FS-ME-LOGRADOURO    PIC X(60).
           05 FS-ME-NUMERO        PIC X(10).
           05 FS-ME-COMPLEMENTO   PIC X(30).
           05 FS-ME-BAIRRO        PIC X(40).
           05 FS-ME-CIDADE        PIC X(40).
           05 FS-ME-UF            PIC X(2).
           05 FS-ME-CEP           PIC 9(8).
           05 FS-ME-PRINCIPAL     PIC X(1).

       FD RELREJ
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FILE-STATUS.
           05 WS-FS-MOVEND        PIC X(2) VALUE '00'.
           05 WS-FS-RELREJ        PIC X(2) VALUE '00'.
       01 WS-FLAGS.
           05 WS-FIM-MOVEND       PIC X(1) VALUE 'N'.
               88 FIM-MOVEND                VALUE 'S'.
       01 WS-CONTADORES.
           05 WS-CT-LIDOS         PIC 9(9) VALUE 0.
           05 WS-CT-OK            PIC 9(9) VALUE 0.
           05 WS-CT-REJ           PIC 9(9) VALUE 0.
           05 WS-CT-COMMIT        PIC 9(5) VALUE 0.
           05 WS-LIM-COMMIT       PIC 9(5) VALUE 500.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-NUM-CLIENTE          PIC S9(11) COMP-3.
       01 WS-MOTIVO               PIC X(60) VALUE SPACES.

       EXEC SQL INCLUDE SQLCA     END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR UNTIL FIM-MOVEND
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CADB0020 - INICIO MANUTENCAO ENDERECOS'
           OPEN INPUT MOVEND
           OPEN OUTPUT RELREJ
           PERFORM 1100-LER-MOVEND.

       1100-LER-MOVEND.
           READ MOVEND AT END MOVE 'S' TO WS-FIM-MOVEND END-READ.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           MOVE SPACES TO WS-MOTIVO
      *-- Buscar NUM_CLIENTE pelo CPF/CNPJ
           EXEC SQL
               SELECT NUM_CLIENTE INTO :WS-NUM-CLIENTE
               FROM CAD_CLIENTE
               WHERE NUM_CPF_CNPJ = :FS-ME-CPF-CNPJ
               AND   IND_SITUACAO = 'A'
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               MOVE 'CLIENTE NAO ENCONTRADO' TO WS-MOTIVO
               PERFORM 2900-GRAVAR-REJEITO
               ADD 1 TO WS-CT-REJ
               GO TO 2000-PROXREG
           END-IF
           EVALUATE TRUE
               WHEN ME-INCLUSAO
                   EXEC SQL
                       INSERT INTO CAD_ENDERECO
                           (NUM_CLIENTE, SEQ_ENDERECO, TIP_ENDERECO,
                            DSC_LOGRADOURO, NUM_LOGRADOURO, DSC_COMPLEMENTO,
                            NOM_BAIRRO, NOM_CIDADE, COD_UF, NUM_CEP,
                            IND_PRINCIPAL, DAT_ATUALIZACAO)
                       VALUES
                           (:WS-NUM-CLIENTE, :FS-ME-SEQ, :FS-ME-TIPO,
                            :FS-ME-LOGRADOURO, :FS-ME-NUMERO,
                            :FS-ME-COMPLEMENTO, :FS-ME-BAIRRO,
                            :FS-ME-CIDADE, :FS-ME-UF, :FS-ME-CEP,
                            :FS-ME-PRINCIPAL, CURRENT TIMESTAMP)
                   END-EXEC
               WHEN ME-ALTERACAO
                   EXEC SQL
                       UPDATE CAD_ENDERECO
                       SET DSC_LOGRADOURO = :FS-ME-LOGRADOURO,
                           NUM_LOGRADOURO = :FS-ME-NUMERO,
                           NOM_CIDADE     = :FS-ME-CIDADE,
                           COD_UF         = :FS-ME-UF,
                           NUM_CEP        = :FS-ME-CEP,
                           IND_PRINCIPAL  = :FS-ME-PRINCIPAL,
                           DAT_ATUALIZACAO = CURRENT TIMESTAMP
                       WHERE NUM_CLIENTE  = :WS-NUM-CLIENTE
                       AND   SEQ_ENDERECO = :FS-ME-SEQ
                   END-EXEC
               WHEN ME-EXCLUSAO
                   EXEC SQL
                       DELETE FROM CAD_ENDERECO
                       WHERE NUM_CLIENTE  = :WS-NUM-CLIENTE
                       AND   SEQ_ENDERECO = :FS-ME-SEQ
                   END-EXEC
           END-EVALUATE
           IF SQLCODE = 0
               ADD 1 TO WS-CT-OK
           ELSE
               MOVE 'ERRO SQL OPERACAO ENDERECO' TO WS-MOTIVO
               PERFORM 2900-GRAVAR-REJEITO
               ADD 1 TO WS-CT-REJ
               IF WS-RETORNO < 8 THEN MOVE 8 TO WS-RETORNO
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-PROXREG.
           PERFORM 1100-LER-MOVEND.

       2900-GRAVAR-REJEITO.
           DISPLAY 'REJEITADO CPF=' FS-ME-CPF-CNPJ ' ' WS-MOTIVO
           WRITE FS-RELREJ FROM WS-MOTIVO.

       9000-FINALIZAR.
           EXEC SQL COMMIT END-EXEC
           CLOSE MOVEND
           CLOSE RELREJ
           DISPLAY 'CADB0020 - FIM - LIDOS=' WS-CT-LIDOS
               ' OK=' WS-CT-OK ' REJ=' WS-CT-REJ.

       END PROGRAM CADB0020.

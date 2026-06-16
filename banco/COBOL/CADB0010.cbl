      *----------------------------------------------------------------*
      * PROGRAMA : CADB0010                                            *
      * DESCRICAO: MANUTENCAO DE CADASTRO DE CLIENTES                 *
      * MODULO   : CAD - Cadastro                                      *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * ENTRADAS : MOVCAD   - Arquivo de movimentacao de cadastro      *
      *              Layout: TIP-OPER(1) NUM-CPF-CNPJ(14)             *
      *                      TIP-PESSOA(1) NOM-CLIENTE(60)            *
      *                      DAT-NASCIMENTO(10) COD-SEGMENTO(2)       *
      *                      IND-SITUACAO(1)                           *
      * SAIDAS   : RELREJ   - Relatorio de registros rejeitados        *
      *            Atualizacao em CAD_CLIENTE e CAD_ENDERECO (DB2)    *
      *                                                                *
      * RETORNO  : 0=OK 4=Avisos 8=Erros 12=Abend                    *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CADB0010.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT MOVCAD   ASSIGN TO MOVCAD
                           ORGANIZATION IS SEQUENTIAL
                           ACCESS MODE IS SEQUENTIAL
                           FILE STATUS IS WS-FS-MOVCAD.
           SELECT RELREJ   ASSIGN TO RELREJ
                           ORGANIZATION IS SEQUENTIAL
                           ACCESS MODE IS SEQUENTIAL
                           FILE STATUS IS WS-FS-RELREJ.

       DATA DIVISION.
       FILE SECTION.

       FD MOVCAD
           RECORDING MODE F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 89 CHARACTERS.
       01 FS-MOVCAD.
           05 FS-MV-OPERACAO      PIC X(1).
               88 MV-INCLUSAO               VALUE 'I'.
               88 MV-ALTERACAO              VALUE 'A'.
               88 MV-EXCLUSAO               VALUE 'E'.
           05 FS-MV-CPF-CNPJ      PIC 9(14).
           05 FS-MV-TIP-PESSOA    PIC X(1).
           05 FS-MV-NOME          PIC X(60).
           05 FS-MV-NASCIMENTO    PIC X(10).
           05 FS-MV-SEGMENTO      PIC X(2).
           05 FS-MV-SITUACAO      PIC X(1).

       FD RELREJ
           RECORDING MODE F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELREJ               PIC X(132).

       WORKING-STORAGE SECTION.

       01 WS-FILE-STATUS.
           05 WS-FS-MOVCAD        PIC X(2) VALUE '00'.
           05 WS-FS-RELREJ        PIC X(2) VALUE '00'.

       01 WS-FLAGS.
           05 WS-FIM-MOVCAD       PIC X(1) VALUE 'N'.
               88 FIM-MOVCAD                VALUE 'S'.

       01 WS-CONTADORES.
           05 WS-CT-LIDOS         PIC 9(9) VALUE 0.
           05 WS-CT-PROCESSADOS   PIC 9(9) VALUE 0.
           05 WS-CT-REJEITADOS    PIC 9(9) VALUE 0.
           05 WS-CT-COMMIT        PIC 9(5) VALUE 0.
           05 WS-LIM-COMMIT       PIC 9(5) VALUE 500.

       01 WS-RETORNO              PIC 9(4) VALUE 0.

       01 WS-NUM-CLIENTE          PIC S9(11) COMP-3 VALUE 0.
       01 WS-DATA-ATUAL           PIC X(26).
       01 WS-DOCTO-VALID          PIC X(1).

       01 WS-REL-LINHA.
           05 FILLER              PIC X(1)  VALUE ' '.
           05 WS-RL-OPER          PIC X(1).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CPF           PIC X(14).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-NOME          PIC X(40).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-MOTIVO        PIC X(60).
           05 FILLER              PIC X(10).

       EXEC SQL INCLUDE SQLCA    END-EXEC.
       EXEC SQL INCLUDE DCLCADCLI END-EXEC.

       COPY CPYERRO.
       COPY CPYAUDIT.

       PROCEDURE DIVISION.

       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR
               UNTIL FIM-MOVCAD
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CADB0010 - INICIO PROCESSAMENTO'
           OPEN INPUT  MOVCAD
           OPEN OUTPUT RELREJ
           IF WS-FS-MOVCAD NOT = '00'
               MOVE 'CADB0010'   TO WS-ERR-PROGRAMA
               MOVE '1000-INICIALIZAR' TO WS-ERR-PARAGRAFO
               MOVE 12           TO WS-ERR-SEVERITY
               MOVE 'ERRO OPEN MOVCAD' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
           END-IF
           PERFORM 1100-LER-MOVCAD.

       1100-LER-MOVCAD.
           READ MOVCAD
               AT END MOVE 'S' TO WS-FIM-MOVCAD
           END-READ
           IF WS-FS-MOVCAD NOT = '00'
           AND WS-FS-MOVCAD NOT = '10'
               MOVE 'CADB0010'   TO WS-ERR-PROGRAMA
               MOVE '1100-LER-MOVCAD' TO WS-ERR-PARAGRAFO
               MOVE 8            TO WS-ERR-SEVERITY
               MOVE 'ERRO LEITURA MOVCAD' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2000-PROCESSAR.
           ADD 1 TO WS-CT-LIDOS
           PERFORM 2100-VALIDAR-REGISTRO
           IF WS-DOCTO-VALID = 'S'
               PERFORM 2200-EXECUTAR-OPERACAO
               ADD 1 TO WS-CT-PROCESSADOS
           ELSE
               ADD 1 TO WS-CT-REJEITADOS
               IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               PERFORM 2900-COMMIT
           END-IF
           PERFORM 1100-LER-MOVCAD.

       2100-VALIDAR-REGISTRO.
           MOVE 'S' TO WS-DOCTO-VALID
      *-- Validar tipo de operacao
           IF FS-MV-OPERACAO NOT = 'I'
           AND FS-MV-OPERACAO NOT = 'A'
           AND FS-MV-OPERACAO NOT = 'E'
               MOVE 'N' TO WS-DOCTO-VALID
               PERFORM 2110-GRAVAR-REJEITO
               GO TO 2100-EXIT
           END-IF
      *-- Validar documento
           CALL 'CADS0100'
               USING FS-MV-TIP-PESSOA
                     FS-MV-CPF-CNPJ
                     WS-DOCTO-VALID
           IF WS-DOCTO-VALID = 'N'
               PERFORM 2110-GRAVAR-REJEITO
               GO TO 2100-EXIT
           END-IF
      *-- Validar segmento
           EXEC SQL
               SELECT COUNT(*)
               INTO :WS-NUM-CLIENTE
               FROM CAD_SEGMENTO
               WHERE COD_SEGMENTO = :FS-MV-SEGMENTO
               AND   IND_ATIVO    = 'S'
           END-EXEC
           IF SQLCODE NOT = 0 OR WS-NUM-CLIENTE = 0
               MOVE 'N' TO WS-DOCTO-VALID
               MOVE 'SEGMENTO INVALIDO' TO WS-RL-MOTIVO
               PERFORM 2110-GRAVAR-REJEITO
           END-IF.
       2100-EXIT. EXIT.

       2110-GRAVAR-REJEITO.
           MOVE FS-MV-OPERACAO  TO WS-RL-OPER
           MOVE FS-MV-CPF-CNPJ  TO WS-RL-CPF
           MOVE FS-MV-NOME(1:40) TO WS-RL-NOME
           IF WS-RL-MOTIVO = SPACES
               MOVE 'DOCUMENTO CPF/CNPJ INVALIDO' TO WS-RL-MOTIVO
           END-IF
           WRITE FS-RELREJ FROM WS-REL-LINHA
           MOVE SPACES TO WS-RL-MOTIVO.

       2200-EXECUTAR-OPERACAO.
           EVALUATE TRUE
               WHEN MV-INCLUSAO
                   PERFORM 2210-INCLUIR-CLIENTE
               WHEN MV-ALTERACAO
                   PERFORM 2220-ALTERAR-CLIENTE
               WHEN MV-EXCLUSAO
                   PERFORM 2230-EXCLUIR-CLIENTE
           END-EVALUATE.

       2210-INCLUIR-CLIENTE.
      *-- Buscar proximo numero de cliente via sequence
           EXEC SQL
               SELECT NEXT VALUE FOR SEQ_CLIENTE
               INTO :WS-NUM-CLIENTE
               FROM SYSIBM.SYSDUMMY1
           END-EXEC
           MOVE FUNCTION CURRENT-DATE TO WS-DATA-ATUAL
           MOVE WS-NUM-CLIENTE        TO NUM-CLIENTE
           MOVE FS-MV-TIP-PESSOA      TO TIP-PESSOA
           MOVE FS-MV-CPF-CNPJ        TO NUM-CPF-CNPJ
           MOVE FS-MV-NOME            TO NOM-CLIENTE
           MOVE FS-MV-NASCIMENTO      TO DAT-NASCIMENTO
           MOVE FS-MV-SEGMENTO        TO COD-SEGMENTO
           MOVE 'A'                   TO IND-SITUACAO
           MOVE WS-DATA-ATUAL         TO DAT-CADASTRO
           MOVE WS-DATA-ATUAL         TO DAT-ATUALIZACAO
           EXEC SQL
               INSERT INTO CAD_CLIENTE
                   (NUM_CLIENTE, TIP_PESSOA, NUM_CPF_CNPJ,
                    NOM_CLIENTE, DAT_NASCIMENTO, COD_SEGMENTO,
                    IND_SITUACAO, DAT_CADASTRO, DAT_ATUALIZACAO)
               VALUES
                   (:NUM-CLIENTE, :TIP-PESSOA, :NUM-CPF-CNPJ,
                    :NOM-CLIENTE, :DAT-NASCIMENTO:IND-NULL-NASCIMENTO,
                    :COD-SEGMENTO, :IND-SITUACAO,
                    CURRENT TIMESTAMP, CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CADB0010'         TO WS-ERR-PROGRAMA
               MOVE '2210-INCLUIR'     TO WS-ERR-PARAGRAFO
               MOVE SQLCODE            TO WS-ERR-SQLCODE
               MOVE 8                  TO WS-ERR-SEVERITY
               MOVE 'ERRO INSERT CAD_CLIENTE' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2220-ALTERAR-CLIENTE.
           EXEC SQL
               UPDATE CAD_CLIENTE
               SET    NOM_CLIENTE     = :NOM-CLIENTE,
                      COD_SEGMENTO    = :COD-SEGMENTO,
                      IND_SITUACAO    = :IND-SITUACAO,
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE  NUM_CPF_CNPJ   = :NUM-CPF-CNPJ
           END-EXEC
           IF SQLCODE = 100
               MOVE 'N' TO WS-DOCTO-VALID
               MOVE 'CLIENTE NAO ENCONTRADO P/ ALTERACAO'
                   TO WS-RL-MOTIVO
               PERFORM 2110-GRAVAR-REJEITO
               ADD 1 TO WS-CT-REJEITADOS
               SUBTRACT 1 FROM WS-CT-PROCESSADOS
           ELSE IF SQLCODE NOT = 0
               MOVE 'CADB0010'         TO WS-ERR-PROGRAMA
               MOVE '2220-ALTERAR'     TO WS-ERR-PARAGRAFO
               MOVE SQLCODE            TO WS-ERR-SQLCODE
               MOVE 8                  TO WS-ERR-SEVERITY
               MOVE 'ERRO UPDATE CAD_CLIENTE' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2230-EXCLUIR-CLIENTE.
           EXEC SQL
               UPDATE CAD_CLIENTE
               SET    IND_SITUACAO    = 'E',
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE  NUM_CPF_CNPJ   = :NUM-CPF-CNPJ
           END-EXEC
           IF SQLCODE NOT = 0 AND SQLCODE NOT = 100
               MOVE 'CADB0010'         TO WS-ERR-PROGRAMA
               MOVE '2230-EXCLUIR'     TO WS-ERR-PARAGRAFO
               MOVE SQLCODE            TO WS-ERR-SQLCODE
               MOVE 8                  TO WS-ERR-SEVERITY
               MOVE 'ERRO EXCL CAD_CLIENTE' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2900-COMMIT.
           EXEC SQL COMMIT END-EXEC
           MOVE 0 TO WS-CT-COMMIT.

       9000-FINALIZAR.
           PERFORM 2900-COMMIT
           CLOSE MOVCAD
           CLOSE RELREJ
           DISPLAY 'CADB0010 - FIM PROCESSAMENTO'
           DISPLAY 'LIDOS       : ' WS-CT-LIDOS
           DISPLAY 'PROCESSADOS : ' WS-CT-PROCESSADOS
           DISPLAY 'REJEITADOS  : ' WS-CT-REJEITADOS
           DISPLAY 'RETORNO     : ' WS-RETORNO.

       END PROGRAM CADB0010.

      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0030                                            *
      * DESCRICAO: CALCULO E LANCAMENTO DE JUROS DE CHEQUE ESPECIAL   *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Alta                                             *
      *                                                                *
      * ENTRADAS : PARMJUROS - SYSIN com data de referencia e taxa    *
      *            Cursor em CTA_CONTA (contas com saldo negativo)    *
      *                                                                *
      * SAIDAS   : INSERT em CTA_LANCAMENTO (historico 30=JUROS CE)   *
      *            UPDATE em CTA_CONTA (novo saldo)                    *
      *            RELATORIO de juros aplicados                        *
      *                                                                *
      * REGRA    : RN-03 Juros incidem sobre saldo devedor no fim dia *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0030.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMJUROS ASSIGN TO PARMJUR
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-PARM.
           SELECT RELJUROS  ASSIGN TO RELJUR
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-RELJUR.

       DATA DIVISION.
       FILE SECTION.

       FD PARMJUROS
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARM.
           05 FS-PARM-DATA-REF    PIC X(10).
           05 FILLER              PIC X(1).
           05 FS-PARM-TAXA        PIC 9(2)V9999.
           05 FILLER              PIC X(63).

       FD RELJUROS
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELJUROS             PIC X(132).

       WORKING-STORAGE SECTION.

       01 WS-FILE-STATUS.
           05 WS-FS-PARM          PIC X(2) VALUE '00'.
           05 WS-FS-RELJUR        PIC X(2) VALUE '00'.

       01 WS-PARM.
           05 WS-DATA-REF         PIC X(10).
           05 WS-TAXA-JUROS       PIC 9(2)V9999 VALUE 0.

       01 WS-CONTADORES.
           05 WS-CT-CONTAS        PIC 9(9)     VALUE 0.
           05 WS-CT-JUROS         PIC 9(9)     VALUE 0.
           05 WS-VL-TOTAL-JUROS   PIC S9(15)V99 COMP-3 VALUE 0.
           05 WS-CT-COMMIT        PIC 9(5)     VALUE 0.
           05 WS-LIM-COMMIT       PIC 9(5)     VALUE 500.

       01 WS-RETORNO              PIC 9(4)     VALUE 0.
       01 WS-VALOR-JUROS          PIC S9(13)V99 COMP-3.
       01 WS-NOVO-SALDO           PIC S9(13)V99 COMP-3.
       01 WS-SEQ-LANCAMENTO       PIC S9(9) COMP-3.

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-AGENCIA       PIC 9(4).
           05 FILLER              PIC X(1)  VALUE '-'.
           05 WS-RL-CONTA         PIC 9(10).
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-SALDO         PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-JUROS         PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-NOVO-SALDO    PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(11).

       EXEC SQL INCLUDE SQLCA      END-EXEC.
       EXEC SQL INCLUDE DCLCTACTA  END-EXEC.
       EXEC SQL INCLUDE DCLCTALANC END-EXEC.

       COPY CPYERRO.

      *-- Cursor para contas com saldo negativo
           EXEC SQL
               DECLARE CUR-CONTAS-DEVEDOR CURSOR FOR
               SELECT NUM_AGENCIA, NUM_CONTA, VAL_SALDO
               FROM   CTA_CONTA
               WHERE  VAL_SALDO   < 0
               AND    IND_SITUACAO = 'A'
               ORDER BY NUM_AGENCIA, NUM_CONTA
               FOR UPDATE OF VAL_SALDO, DAT_ATUALIZACAO
           END-EXEC.

       PROCEDURE DIVISION.

       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR-CURSOR
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CTAB0030 - INICIO - JUROS CHEQUE ESPECIAL'
           OPEN INPUT  PARMJUROS
           OPEN OUTPUT RELJUROS
           READ PARMJUROS
           MOVE FS-PARM-DATA-REF  TO WS-DATA-REF
           MOVE FS-PARM-TAXA      TO WS-TAXA-JUROS
           DISPLAY 'DATA REF  : ' WS-DATA-REF
           DISPLAY 'TAXA JUROS: ' WS-TAXA-JUROS
           CLOSE PARMJUROS
           EXEC SQL
               OPEN CUR-CONTAS-DEVEDOR
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0030'    TO WS-ERR-PROGRAMA
               MOVE '1000-INIT'   TO WS-ERR-PARAGRAFO
               MOVE SQLCODE       TO WS-ERR-SQLCODE
               MOVE 12            TO WS-ERR-SEVERITY
               MOVE 'ERRO OPEN CURSOR JUROS' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
           END-IF.

       2000-PROCESSAR-CURSOR.
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-CONTAS-DEVEDOR
                   INTO :NUM-AGENCIA, :NUM-CONTA, :VAL-SALDO
               END-EXEC
               IF SQLCODE = 0
                   ADD 1 TO WS-CT-CONTAS
                   PERFORM 2100-CALCULAR-JUROS
                   PERFORM 2200-APLICAR-JUROS
                   PERFORM 2300-GRAVAR-LANCAMENTO
                   ADD 1 TO WS-CT-JUROS
                   ADD 1 TO WS-CT-COMMIT
                   IF WS-CT-COMMIT >= WS-LIM-COMMIT
                       PERFORM 2900-COMMIT
                   END-IF
               ELSE IF SQLCODE NOT = 100
                   MOVE 'CTAB0030'     TO WS-ERR-PROGRAMA
                   MOVE '2000-CURSOR'  TO WS-ERR-PARAGRAFO
                   MOVE SQLCODE        TO WS-ERR-SQLCODE
                   MOVE 8              TO WS-ERR-SEVERITY
                   MOVE 'ERRO FETCH CURSOR' TO WS-ERR-MENSAGEM
                   CALL 'CORS0900' USING WS-AREA-ERRO
                   MOVE 8 TO WS-RETORNO
               END-IF
           END-PERFORM.

       2100-CALCULAR-JUROS.
      *-- RN-03: Juros sobre saldo devedor (VAL-SALDO negativo)
           COMPUTE WS-VALOR-JUROS =
               (VAL-SALDO * -1) * (WS-TAXA-JUROS / 100)
           COMPUTE WS-VALOR-JUROS =
               FUNCTION INTEGER(WS-VALOR-JUROS * 100) / 100
           COMPUTE WS-NOVO-SALDO = VAL-SALDO - WS-VALOR-JUROS
           ADD WS-VALOR-JUROS TO WS-VL-TOTAL-JUROS.

       2200-APLICAR-JUROS.
           EXEC SQL
               UPDATE CTA_CONTA
               SET    VAL_SALDO       = :WS-NOVO-SALDO,
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE CURRENT OF CUR-CONTAS-DEVEDOR
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0030'     TO WS-ERR-PROGRAMA
               MOVE '2200-UPDAT'   TO WS-ERR-PARAGRAFO
               MOVE SQLCODE        TO WS-ERR-SQLCODE
               MOVE 8              TO WS-ERR-SEVERITY
               MOVE 'ERRO UPDATE SALDO JUROS' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2300-GRAVAR-LANCAMENTO.
           EXEC SQL
               SELECT COALESCE(MAX(SEQ_LANCAMENTO), 0) + 1
               INTO  :WS-SEQ-LANCAMENTO
               FROM  CTA_LANCAMENTO
               WHERE NUM_AGENCIA   = :NUM-AGENCIA
               AND   NUM_CONTA     = :NUM-CONTA
               AND   DAT_MOVIMENTO = :WS-DATA-REF
           END-EXEC
           EXEC SQL
               INSERT INTO CTA_LANCAMENTO
                   (NUM_AGENCIA, NUM_CONTA, DAT_MOVIMENTO,
                    SEQ_LANCAMENTO, COD_HISTORICO, IND_DEB_CRED,
                    VAL_LANCAMENTO, VAL_SALDO_APOS, DSC_COMPLEMENTO,
                    TS_LANCAMENTO)
               VALUES
                   (:NUM-AGENCIA, :NUM-CONTA, :WS-DATA-REF,
                    :WS-SEQ-LANCAMENTO, 30, 'D',
                    :WS-VALOR-JUROS, :WS-NOVO-SALDO,
                    'JUROS CHEQUE ESPECIAL',
                    CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0030'     TO WS-ERR-PROGRAMA
               MOVE '2300-INSERT'  TO WS-ERR-PARAGRAFO
               MOVE SQLCODE        TO WS-ERR-SQLCODE
               MOVE 8              TO WS-ERR-SEVERITY
               MOVE 'ERRO INSERT LANCAMENTO JUROS' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           ELSE
               MOVE NUM-AGENCIA    TO WS-RL-AGENCIA
               MOVE NUM-CONTA      TO WS-RL-CONTA
               MOVE VAL-SALDO      TO WS-RL-SALDO
               MOVE WS-VALOR-JUROS TO WS-RL-JUROS
               MOVE WS-NOVO-SALDO  TO WS-RL-NOVO-SALDO
               WRITE FS-RELJUROS FROM WS-REL-LINHA
           END-IF.

       2900-COMMIT.
           EXEC SQL COMMIT END-EXEC
           MOVE 0 TO WS-CT-COMMIT.

       9000-FINALIZAR.
           EXEC SQL CLOSE CUR-CONTAS-DEVEDOR END-EXEC
           PERFORM 2900-COMMIT
           CLOSE RELJUROS
           DISPLAY 'CTAB0030 - FIM - JUROS CHEQUE ESPECIAL'
           DISPLAY 'CONTAS DEVEDORAS: ' WS-CT-CONTAS
           DISPLAY 'JUROS APLICADOS : ' WS-CT-JUROS
           DISPLAY 'TOTAL JUROS     : ' WS-VL-TOTAL-JUROS
           DISPLAY 'RETORNO         : ' WS-RETORNO.

       END PROGRAM CTAB0030.

      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0020                                            *
      * DESCRICAO: FECHAMENTO DE FATURA DO CARTAO (UC-02)             *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Alta                                             *
      *                                                                *
      * ENTRADAS : PARMFAT  - ANO-MES de referencia (AAAAMM)          *
      *                                                                *
      * SAIDAS   : INSERT/UPDATE em CRT_FATURA                         *
      *            UPDATE em CRT_CARTAO (limite disponivel)            *
      *            RELFAT   - Relatorio de faturas fechadas            *
      *                                                                *
      * REGRAS   : RN-04 Limite recomposto no pagamento                *
      *            RN-05 Pagamento minimo = maior entre PCT e piso     *
      *            RN-06 Rotativo sobre parcela nao paga anterior      *
      *            UC-02 Cartao cancelado nao fatura                   *
      *            UC-02 Competencia ja fechada rejeitada              *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0020.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMFAT   ASSIGN TO PARMFAT
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-PARM.
           SELECT RELFAT    ASSIGN TO RELFAT
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-RELFAT.

       DATA DIVISION.
       FILE SECTION.

       FD PARMFAT
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARM-FAT.
           05 FS-PF-ANO-MES       PIC 9(6).
           05 FILLER              PIC X(1).
           05 FS-PF-PCT-MIN       PIC 9(3)V99.
           05 FILLER              PIC X(1).
           05 FS-PF-PISO-MIN      PIC 9(9)V99.
           05 FILLER              PIC X(1).
           05 FS-PF-PCT-ROTATIVO  PIC 9(2)V9999.
           05 FILLER              PIC X(47).

       FD RELFAT
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELFAT               PIC X(132).

       WORKING-STORAGE SECTION.

       01 WS-FILE-STATUS.
           05 WS-FS-PARM          PIC X(2) VALUE '00'.
           05 WS-FS-RELFAT        PIC X(2) VALUE '00'.

       01 WS-PARM.
           05 WS-ANO-MES          PIC S9(6)   COMP-3.
           05 WS-PCT-MINIMO       PIC 9(3)V99 VALUE 15.
           05 WS-PISO-MINIMO      PIC 9(9)V99 VALUE 50.
           05 WS-PCT-ROTATIVO     PIC 9(2)V9999 VALUE 9.99.

       01 WS-CONTADORES.
           05 WS-CT-CARTOES       PIC 9(9)     VALUE 0.
           05 WS-CT-FATURADOS     PIC 9(9)     VALUE 0.
           05 WS-CT-CANCELADOS    PIC 9(9)     VALUE 0.
           05 WS-CT-JA-FECHADOS   PIC 9(9)     VALUE 0.
           05 WS-CT-COMMIT        PIC 9(5)     VALUE 0.
           05 WS-LIM-COMMIT       PIC 9(5)     VALUE 200.

       01 WS-RETORNO              PIC 9(4)     VALUE 0.

       01 WS-CARTAO-VARS.
           05 WS-NUM-CARTAO       PIC S9(16)  COMP-3.
           05 WS-LIM-TOTAL        PIC S9(13)V99 COMP-3.
           05 WS-LIM-DISP         PIC S9(13)V99 COMP-3.
           05 WS-STAT-CARTAO      PIC X(1).
           05 WS-DIA-VENC         PIC S9(2)   COMP-3.

       01 WS-FATURA-VARS.
           05 WS-TOTAL-TRANSACOES PIC S9(13)V99 COMP-3.
           05 WS-VAL-ROTATIVO     PIC S9(13)V99 COMP-3.
           05 WS-ENCARGO-ROT      PIC S9(13)V99 COMP-3.
           05 WS-TOTAL-FATURA     PIC S9(13)V99 COMP-3.
           05 WS-PAGTO-MIN-PCT    PIC S9(13)V99 COMP-3.
           05 WS-PAGTO-MIN-FINAL  PIC S9(13)V99 COMP-3.
           05 WS-DAT-VENCIMENTO   PIC X(10).
           05 WS-EXIST-FATURA     PIC S9(4)   COMP-3.

       01 WS-ANO-MES-ANT          PIC S9(6) COMP-3.

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CARTAO        PIC 9(16).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-ANO-MES       PIC 9(6).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-TOTAL         PIC ZZZ.ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-MINIMO        PIC ZZZ.ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-VENC          PIC X(10).
           05 FILLER              PIC X(18).

       EXEC SQL INCLUDE SQLCA    END-EXEC.
       EXEC SQL INCLUDE DCLCRTCAR END-EXEC.
       EXEC SQL INCLUDE DCLCRTFAT END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-CARTOES CURSOR FOR
               SELECT NUM_CARTAO, VAL_LIMITE, VAL_LIMITE_DISP,
                      IND_SITUACAO, DIA_VENCIMENTO
               FROM   CRT_CARTAO
               WHERE  IND_SITUACAO IN ('A', 'B')
               ORDER  BY NUM_CARTAO
               FOR UPDATE OF VAL_LIMITE_DISP
           END-EXEC.

       PROCEDURE DIVISION.

       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR-CARTOES
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CRTB0020 - INICIO - FECHAMENTO DE FATURA'
           OPEN INPUT  PARMFAT
           OPEN OUTPUT RELFAT
           READ PARMFAT
           MOVE FS-PF-ANO-MES      TO WS-ANO-MES
           MOVE FS-PF-PCT-MIN      TO WS-PCT-MINIMO
           MOVE FS-PF-PISO-MIN     TO WS-PISO-MINIMO
           MOVE FS-PF-PCT-ROTATIVO TO WS-PCT-ROTATIVO
           CLOSE PARMFAT
           DISPLAY 'ANO/MES REF   : ' WS-ANO-MES
           DISPLAY 'PCT MINIMO    : ' WS-PCT-MINIMO
           DISPLAY 'PISO MINIMO   : ' WS-PISO-MINIMO
           DISPLAY 'PCT ROTATIVO  : ' WS-PCT-ROTATIVO
           EXEC SQL OPEN CUR-CARTOES END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CRTB0020'  TO WS-ERR-PROGRAMA
               MOVE '1000-INIT' TO WS-ERR-PARAGRAFO
               MOVE SQLCODE     TO WS-ERR-SQLCODE
               MOVE 12          TO WS-ERR-SEVERITY
               MOVE 'ERRO OPEN CURSOR CARTOES' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
           END-IF.

       2000-PROCESSAR-CARTOES.
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-CARTOES
                   INTO :WS-NUM-CARTAO, :WS-LIM-TOTAL,
                        :WS-LIM-DISP, :WS-STAT-CARTAO,
                        :WS-DIA-VENC
               END-EXEC
               IF SQLCODE = 0
                   ADD 1 TO WS-CT-CARTOES
                   EVALUATE TRUE
                       WHEN WS-STAT-CARTAO = 'C'
                           ADD 1 TO WS-CT-CANCELADOS
                       WHEN OTHER
                           PERFORM 2100-VERIFICAR-FATURA-EXISTENTE
                           IF WS-EXIST-FATURA = 0
                               PERFORM 2200-CALCULAR-ROTATIVO
                               PERFORM 2300-TOTALIZAR-TRANSACOES
                               PERFORM 2400-GERAR-FATURA
                               ADD 1 TO WS-CT-FATURADOS
                           ELSE
                               ADD 1 TO WS-CT-JA-FECHADOS
                           END-IF
                   END-EVALUATE
                   ADD 1 TO WS-CT-COMMIT
                   IF WS-CT-COMMIT >= WS-LIM-COMMIT
                       PERFORM 2900-COMMIT
                   END-IF
               ELSE IF SQLCODE NOT = 100
                   MOVE 'CRTB0020'    TO WS-ERR-PROGRAMA
                   MOVE '2000-FETCH'  TO WS-ERR-PARAGRAFO
                   MOVE SQLCODE       TO WS-ERR-SQLCODE
                   MOVE 8             TO WS-ERR-SEVERITY
                   MOVE 'ERRO FETCH CARTOES' TO WS-ERR-MENSAGEM
                   CALL 'CORS0900' USING WS-AREA-ERRO
                   MOVE 8 TO WS-RETORNO
               END-IF
           END-PERFORM.

       2100-VERIFICAR-FATURA-EXISTENTE.
      *-- UC-02: Competencia ja fechada rejeitada
           EXEC SQL
               SELECT COUNT(*)
               INTO  :WS-EXIST-FATURA
               FROM   CRT_FATURA
               WHERE  NUM_CARTAO  = :WS-NUM-CARTAO
               AND    ANO_MES_REF = :WS-ANO-MES
               AND    IND_SITUACAO = 'F'
               WITH UR
           END-EXEC.

       2200-CALCULAR-ROTATIVO.
      *-- RN-06: Rotativo sobre valor nao pago da fatura anterior
           COMPUTE WS-ANO-MES-ANT = WS-ANO-MES - 1
           IF WS-ANO-MES-ANT MOD 100 = 0
               COMPUTE WS-ANO-MES-ANT = WS-ANO-MES-ANT - 88
           END-IF
           EXEC SQL
               SELECT COALESCE(VAL_TOTAL_FATURA - VAL_PAGO, 0)
               INTO  :WS-VAL-ROTATIVO
               FROM   CRT_FATURA
               WHERE  NUM_CARTAO  = :WS-NUM-CARTAO
               AND    ANO_MES_REF = :WS-ANO-MES-ANT
               AND    IND_SITUACAO IN ('F', 'A')
               WITH UR
           END-EXEC
           IF SQLCODE = 100
               MOVE 0 TO WS-VAL-ROTATIVO
           END-IF
           IF WS-VAL-ROTATIVO > 0
               COMPUTE WS-ENCARGO-ROT =
                   WS-VAL-ROTATIVO * (WS-PCT-ROTATIVO / 100)
           ELSE
               MOVE 0 TO WS-ENCARGO-ROT
           END-IF.

       2300-TOTALIZAR-TRANSACOES.
           EXEC SQL
               SELECT COALESCE(
                   SUM(CASE WHEN IND_ESTORNO = 'N'
                            THEN VAL_TRANSACAO
                            ELSE -VAL_TRANSACAO END), 0)
               INTO  :WS-TOTAL-TRANSACOES
               FROM   CRT_TRANSACAO
               WHERE  NUM_CARTAO  = :WS-NUM-CARTAO
               AND    ANO_MES_REF = :WS-ANO-MES
               WITH UR
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 0 TO WS-TOTAL-TRANSACOES
           END-IF
           COMPUTE WS-TOTAL-FATURA =
               WS-TOTAL-TRANSACOES + WS-VAL-ROTATIVO + WS-ENCARGO-ROT.

       2400-GERAR-FATURA.
      *-- RN-05: Pagamento minimo = maior entre PCT e piso
           COMPUTE WS-PAGTO-MIN-PCT =
               WS-TOTAL-FATURA * (WS-PCT-MINIMO / 100)
           IF WS-PAGTO-MIN-PCT > WS-PISO-MINIMO
               MOVE WS-PAGTO-MIN-PCT TO WS-PAGTO-MIN-FINAL
           ELSE
               MOVE WS-PISO-MINIMO   TO WS-PAGTO-MIN-FINAL
           END-IF
           IF WS-PAGTO-MIN-FINAL > WS-TOTAL-FATURA
               MOVE WS-TOTAL-FATURA  TO WS-PAGTO-MIN-FINAL
           END-IF
      *-- Montar data vencimento (DIA_VENCIMENTO do mes seguinte)
           MOVE FUNCTION CURRENT-DATE(1:7) TO WS-DAT-VENCIMENTO(1:7)
           STRING WS-DAT-VENCIMENTO(1:5) DELIMITED SIZE
                  '-'                    DELIMITED SIZE
                  WS-DIA-VENC            DELIMITED SIZE
                  INTO WS-DAT-VENCIMENTO
           EXEC SQL
               INSERT INTO CRT_FATURA
                   (NUM_CARTAO, ANO_MES_REF, VAL_TOTAL_FATURA,
                    VAL_PAGAMENTO_MIN, DAT_VENCIMENTO,
                    VAL_PAGO, VAL_ROTATIVO, PCT_ROTATIVO,
                    IND_SITUACAO, DAT_FECHAMENTO)
               VALUES
                   (:WS-NUM-CARTAO, :WS-ANO-MES, :WS-TOTAL-FATURA,
                    :WS-PAGTO-MIN-FINAL, :WS-DAT-VENCIMENTO,
                    0, :WS-VAL-ROTATIVO, :WS-PCT-ROTATIVO,
                    'F', CURRENT DATE)
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CRTB0020'       TO WS-ERR-PROGRAMA
               MOVE '2400-INSERT'    TO WS-ERR-PARAGRAFO
               MOVE SQLCODE          TO WS-ERR-SQLCODE
               MOVE 8                TO WS-ERR-SEVERITY
               MOVE 'ERRO INSERT CRT_FATURA' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           ELSE
               MOVE WS-NUM-CARTAO      TO WS-RL-CARTAO
               MOVE WS-ANO-MES         TO WS-RL-ANO-MES
               MOVE WS-TOTAL-FATURA    TO WS-RL-TOTAL
               MOVE WS-PAGTO-MIN-FINAL TO WS-RL-MINIMO
               MOVE WS-DAT-VENCIMENTO  TO WS-RL-VENC
               WRITE FS-RELFAT FROM WS-REL-LINHA
           END-IF.

       2900-COMMIT.
           EXEC SQL COMMIT END-EXEC
           MOVE 0 TO WS-CT-COMMIT.

       9000-FINALIZAR.
           EXEC SQL CLOSE CUR-CARTOES END-EXEC
           PERFORM 2900-COMMIT
           CLOSE RELFAT
           DISPLAY 'CRTB0020 - FIM - FECHAMENTO DE FATURA'
           DISPLAY 'CARTOES PROCESSADOS: ' WS-CT-CARTOES
           DISPLAY 'FATURADOS          : ' WS-CT-FATURADOS
           DISPLAY 'CANCELADOS (SKIP)  : ' WS-CT-CANCELADOS
           DISPLAY 'JA FECHADOS (SKIP) : ' WS-CT-JA-FECHADOS
           DISPLAY 'RETORNO            : ' WS-RETORNO.

       END PROGRAM CRTB0020.

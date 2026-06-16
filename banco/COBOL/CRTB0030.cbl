      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0030                                            *
      * DESCRICAO: PROCESSAMENTO DO CREDITO ROTATIVO                  *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Alta                                             *
      *                                                                *
      * ENTRADAS : PARMROT  - ANO-MES de referencia e taxa rotativo   *
      * SAIDAS   : UPDATE em CRT_FATURA (VAL_ROTATIVO, PCT_ROTATIVO)  *
      *            RELROT   - Relatorio de clientes no rotativo        *
      *                                                                *
      * REGRA    : RN-06 Rotativo sobre parcela nao paga anterior      *
      *            Apenas faturas com situacao 'F' e VAL_PAGO < TOTAL *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0030.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMROT  ASSIGN TO PARMROT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.
           SELECT RELROT   ASSIGN TO RELROT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD PARMROT
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMROT.
           05 FS-PR-ANO-MES       PIC 9(6).
           05 FILLER              PIC X(1).
           05 FS-PR-PCT-ROTATIVO  PIC 9(2)V9999.
           05 FILLER              PIC X(67).

       FD RELROT
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELROT               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-ANO-MES              PIC S9(6)   COMP-3.
       01 WS-PCT-ROTATIVO         PIC 9(2)V9999.
       01 WS-CT-FATURAS           PIC 9(9)    VALUE 0.
       01 WS-CT-ROTATIVO          PIC 9(9)    VALUE 0.
       01 WS-VL-TOTAL-ROT         PIC S9(15)V99 COMP-3.
       01 WS-CT-COMMIT            PIC 9(5)    VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5)    VALUE 200.

       01 WS-CURSOR-VARS.
           05 WS-CUR-CARTAO       PIC S9(16) COMP-3.
           05 WS-CUR-ANO-MES      PIC S9(6)  COMP-3.
           05 WS-CUR-TOTAL        PIC S9(13)V99 COMP-3.
           05 WS-CUR-PAGO         PIC S9(13)V99 COMP-3.
       01 WS-VAL-ROTATIVO-CALC    PIC S9(13)V99 COMP-3.
       01 WS-ENCARGO-ROT          PIC S9(13)V99 COMP-3.

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CARTAO        PIC 9(16).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-ANO-MES       PIC 9(6).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-TOTAL         PIC ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-PAGO          PIC ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-ROTATIVO      PIC ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(18).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-FATURAS-ROT CURSOR FOR
               SELECT NUM_CARTAO, ANO_MES_REF, VAL_TOTAL_FATURA, VAL_PAGO
               FROM   CRT_FATURA
               WHERE  ANO_MES_REF = :WS-ANO-MES
               AND    IND_SITUACAO = 'F'
               AND    VAL_PAGO < VAL_TOTAL_FATURA
               ORDER  BY NUM_CARTAO
               FOR UPDATE OF VAL_ROTATIVO, PCT_ROTATIVO
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0030 - INICIO ROTATIVO CARTAO'
           OPEN INPUT  PARMROT
           OPEN OUTPUT RELROT
           READ PARMROT
           MOVE FS-PR-ANO-MES     TO WS-ANO-MES
           MOVE FS-PR-PCT-ROTATIVO TO WS-PCT-ROTATIVO
           CLOSE PARMROT
           DISPLAY 'ANO-MES: ' WS-ANO-MES ' TAXA: ' WS-PCT-ROTATIVO
           EXEC SQL OPEN CUR-FATURAS-ROT END-EXEC
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-FATURAS-ROT
                   INTO :WS-CUR-CARTAO, :WS-CUR-ANO-MES,
                        :WS-CUR-TOTAL, :WS-CUR-PAGO
               END-EXEC
               IF SQLCODE = 0
                   ADD 1 TO WS-CT-FATURAS
                   PERFORM 2100-CALCULAR-ROTATIVO
                   PERFORM 2200-ATUALIZAR-FATURA
                   ADD 1 TO WS-CT-COMMIT
                   IF WS-CT-COMMIT >= WS-LIM-COMMIT
                       EXEC SQL COMMIT END-EXEC
                       MOVE 0 TO WS-CT-COMMIT
                   END-IF
               END-IF
           END-PERFORM
           EXEC SQL CLOSE CUR-FATURAS-ROT END-EXEC
           EXEC SQL COMMIT END-EXEC
           CLOSE RELROT
           DISPLAY 'CRTB0030 - FIM ROTATIVO'
           DISPLAY 'FATURAS   : ' WS-CT-FATURAS
           DISPLAY 'ROTATIVO  : ' WS-CT-ROTATIVO
           DISPLAY 'TOTAL ROT : ' WS-VL-TOTAL-ROT
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2100-CALCULAR-ROTATIVO.
           COMPUTE WS-VAL-ROTATIVO-CALC = WS-CUR-TOTAL - WS-CUR-PAGO
           COMPUTE WS-ENCARGO-ROT =
               WS-VAL-ROTATIVO-CALC * (WS-PCT-ROTATIVO / 100)
           ADD WS-VAL-ROTATIVO-CALC TO WS-VL-TOTAL-ROT
           ADD 1 TO WS-CT-ROTATIVO.

       2200-ATUALIZAR-FATURA.
           EXEC SQL
               UPDATE CRT_FATURA
               SET    VAL_ROTATIVO = :WS-VAL-ROTATIVO-CALC,
                      PCT_ROTATIVO = :WS-PCT-ROTATIVO
               WHERE  CURRENT OF CUR-FATURAS-ROT
           END-EXEC
           IF SQLCODE = 0
               MOVE WS-CUR-CARTAO      TO WS-RL-CARTAO
               MOVE WS-CUR-ANO-MES     TO WS-RL-ANO-MES
               MOVE WS-CUR-TOTAL       TO WS-RL-TOTAL
               MOVE WS-CUR-PAGO        TO WS-RL-PAGO
               MOVE WS-VAL-ROTATIVO-CALC TO WS-RL-ROTATIVO
               WRITE FS-RELROT FROM WS-REL-LINHA
           ELSE
               MOVE 'CRTB0030'         TO WS-ERR-PROGRAMA
               MOVE '2200-UPDATE'      TO WS-ERR-PARAGRAFO
               MOVE SQLCODE            TO WS-ERR-SQLCODE
               MOVE 8                  TO WS-ERR-SEVERITY
               MOVE 'ERRO UPDATE ROTATIVO' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       END PROGRAM CRTB0030.

      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0060                                            *
      * DESCRICAO: CONCILIACAO DE SALDOS (UC-03)                      *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Muito Alta                                        *
      *                                                                *
      * ENTRADAS : PARMCONC - Data de referencia para conciliacao     *
      *                                                                *
      * SAIDAS   : RELCONC  - Relatorio de divergencias               *
      *            Return code 4 se encontrar divergencia              *
      *                                                                *
      * LOGICA   : Para cada conta, compara saldo armazenado com       *
      *            soma dos lancamentos. Criterio: divergencia zero     *
      *            apos fechamento contabil diario (UC-03).            *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0060.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMCONC  ASSIGN TO PARMCONC
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-PARM.
           SELECT RELCONC   ASSIGN TO RELCONC
                            ORGANIZATION IS SEQUENTIAL
                            FILE STATUS IS WS-FS-RELCONC.

       DATA DIVISION.
       FILE SECTION.

       FD PARMCONC
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARM-CONC.
           05 FS-PC-DATA-INI      PIC X(10).
           05 FILLER              PIC X(1).
           05 FS-PC-DATA-FIM      PIC X(10).
           05 FILLER              PIC X(59).

       FD RELCONC
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELCONC              PIC X(132).

       WORKING-STORAGE SECTION.

       01 WS-FILE-STATUS.
           05 WS-FS-PARM          PIC X(2) VALUE '00'.
           05 WS-FS-RELCONC       PIC X(2) VALUE '00'.

       01 WS-PARM.
           05 WS-DATA-INI         PIC X(10).
           05 WS-DATA-FIM         PIC X(10).

       01 WS-CONTADORES.
           05 WS-CT-CONTAS        PIC 9(9)  VALUE 0.
           05 WS-CT-DIVERGENCIAS  PIC 9(9)  VALUE 0.
           05 WS-CT-OK            PIC 9(9)  VALUE 0.

       01 WS-RETORNO              PIC 9(4)  VALUE 0.

       01 WS-SALDO-CALCULADO      PIC S9(15)V99 COMP-3.
       01 WS-SALDO-ARMAZENADO     PIC S9(15)V99 COMP-3.
       01 WS-DIFERENCA            PIC S9(15)V99 COMP-3.

       01 WS-AGENCIA              PIC S9(4)  COMP-3.
       01 WS-CONTA                PIC S9(10) COMP-3.

       01 WS-REL-CABEC.
           05 FILLER              PIC X(30)
                                  VALUE 'BANCO MODULAR - CONCILIACAO DE'.
           05 FILLER              PIC X(10) VALUE ' SALDOS   '.
           05 FILLER              PIC X(10) VALUE 'DATA INI: '.
           05 WS-RC-DATA-INI      PIC X(10).
           05 FILLER              PIC X(10) VALUE ' DATA FIM:'.
           05 WS-RC-DATA-FIM      PIC X(10).
           05 FILLER              PIC X(52).

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-AGENCIA       PIC 9(4).
           05 FILLER              PIC X(1)  VALUE '-'.
           05 WS-RL-CONTA         PIC 9(10).
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-SALDO-ARQ     PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-SALDO-CALC    PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-RL-DIFERENCA     PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(25).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-CONTAS CURSOR FOR
               SELECT NUM_AGENCIA, NUM_CONTA, VAL_SALDO
               FROM   CTA_CONTA
               WHERE  IND_SITUACAO IN ('A', 'B')
               ORDER  BY NUM_AGENCIA, NUM_CONTA
               WITH UR
           END-EXEC.

       PROCEDURE DIVISION.

       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-PROCESSAR-CONCILIACAO
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CTAB0060 - INICIO - CONCILIACAO DE SALDOS'
           OPEN INPUT  PARMCONC
           OPEN OUTPUT RELCONC
           READ PARMCONC
           MOVE FS-PC-DATA-INI TO WS-DATA-INI
           MOVE FS-PC-DATA-FIM TO WS-DATA-FIM
           CLOSE PARMCONC
           DISPLAY 'PERIODO: ' WS-DATA-INI ' A ' WS-DATA-FIM
           MOVE WS-DATA-INI TO WS-RC-DATA-INI
           MOVE WS-DATA-FIM TO WS-RC-DATA-FIM
           WRITE FS-RELCONC FROM WS-REL-CABEC
           EXEC SQL
               OPEN CUR-CONTAS
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CTAB0060' TO WS-ERR-PROGRAMA
               MOVE '1000-INIT' TO WS-ERR-PARAGRAFO
               MOVE SQLCODE TO WS-ERR-SQLCODE
               MOVE 12 TO WS-ERR-SEVERITY
               MOVE 'ERRO OPEN CURSOR CONTAS' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
           END-IF.

       2000-PROCESSAR-CONCILIACAO.
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-CONTAS
                   INTO :WS-AGENCIA, :WS-CONTA, :WS-SALDO-ARMAZENADO
               END-EXEC
               IF SQLCODE = 0
                   ADD 1 TO WS-CT-CONTAS
                   PERFORM 2100-CALCULAR-SALDO-LANCAMENTOS
                   PERFORM 2200-COMPARAR-SALDOS
               ELSE IF SQLCODE NOT = 100
                   MOVE 'CTAB0060'    TO WS-ERR-PROGRAMA
                   MOVE '2000-FETCH'  TO WS-ERR-PARAGRAFO
                   MOVE SQLCODE       TO WS-ERR-SQLCODE
                   MOVE 8             TO WS-ERR-SEVERITY
                   MOVE 'ERRO FETCH CURSOR' TO WS-ERR-MENSAGEM
                   CALL 'CORS0900' USING WS-AREA-ERRO
                   MOVE 8 TO WS-RETORNO
               END-IF
           END-PERFORM.

       2100-CALCULAR-SALDO-LANCAMENTOS.
      *-- Soma creditos menos debitos no periodo
           EXEC SQL
               SELECT
                 COALESCE(SUM(CASE WHEN IND_DEB_CRED = 'C'
                                   THEN VAL_LANCAMENTO
                                   ELSE -VAL_LANCAMENTO END), 0)
               INTO :WS-SALDO-CALCULADO
               FROM CTA_LANCAMENTO
               WHERE NUM_AGENCIA  = :WS-AGENCIA
               AND   NUM_CONTA    = :WS-CONTA
               AND   DAT_MOVIMENTO BETWEEN :WS-DATA-INI AND :WS-DATA-FIM
               WITH UR
           END-EXEC
           IF SQLCODE NOT = 0 AND SQLCODE NOT = 100
               MOVE 'CTAB0060'     TO WS-ERR-PROGRAMA
               MOVE '2100-CALC'    TO WS-ERR-PARAGRAFO
               MOVE SQLCODE        TO WS-ERR-SQLCODE
               MOVE 8              TO WS-ERR-SEVERITY
               MOVE 'ERRO SUM LANCAMENTOS' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF.

       2200-COMPARAR-SALDOS.
           COMPUTE WS-DIFERENCA = WS-SALDO-ARMAZENADO - WS-SALDO-CALCULADO
           IF WS-DIFERENCA NOT = 0
               ADD 1 TO WS-CT-DIVERGENCIAS
               IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
               MOVE WS-AGENCIA          TO WS-RL-AGENCIA
               MOVE WS-CONTA            TO WS-RL-CONTA
               MOVE WS-SALDO-ARMAZENADO TO WS-RL-SALDO-ARQ
               MOVE WS-SALDO-CALCULADO  TO WS-RL-SALDO-CALC
               MOVE WS-DIFERENCA        TO WS-RL-DIFERENCA
               WRITE FS-RELCONC FROM WS-REL-LINHA
           ELSE
               ADD 1 TO WS-CT-OK
           END-IF.

       9000-FINALIZAR.
           EXEC SQL CLOSE CUR-CONTAS END-EXEC
           CLOSE RELCONC
           DISPLAY 'CTAB0060 - FIM - CONCILIACAO DE SALDOS'
           DISPLAY 'CONTAS VERIFICADAS : ' WS-CT-CONTAS
           DISPLAY 'CONTAS OK          : ' WS-CT-OK
           DISPLAY 'DIVERGENCIAS       : ' WS-CT-DIVERGENCIAS
           DISPLAY 'RETORNO            : ' WS-RETORNO.

       END PROGRAM CTAB0060.

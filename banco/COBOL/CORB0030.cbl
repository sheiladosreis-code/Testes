      *----------------------------------------------------------------*
      * PROGRAMA : CORB0030                                            *
      * DESCRICAO: CONTROLE DE BATCH DIARIO                           *
      * MODULO   : COR - Corporativo                                   *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Baixa                                            *
      *                                                                *
      * FUNCAO   : Registra inicio/fim de cada job do ciclo diario    *
      *            e verifica pre-condicoes (dependencias de jobs).    *
      * MODO     : CALL com parametro INICIO ou FIM e nome do job     *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CORB0030.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMCTRL ASSIGN TO PARMCTR
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.

       DATA DIVISION.
       FILE SECTION.
       FD PARMCTRL
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMCTRL.
           05 FS-PC-ACAO          PIC X(6).
               88 ACAO-INICIO               VALUE 'INICIO'.
               88 ACAO-FIM                  VALUE 'FIM   '.
               88 ACAO-VERIFIC              VALUE 'VERIF '.
           05 FILLER              PIC X(1).
           05 FS-PC-JOBNAME       PIC X(8).
           05 FILLER              PIC X(1).
           05 FS-PC-RETORNO       PIC 9(4).
           05 FILLER              PIC X(60).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-DATA-HORA.
           05 WS-DATA             PIC X(10).
           05 WS-HORA             PIC X(8).
       01 WS-CNT-PREV             PIC S9(9) COMP-3.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-DATA
           MOVE FUNCTION FUNCTION CURRENT-DATE(12:8) TO WS-HORA
           OPEN INPUT PARMCTRL
           READ PARMCTRL
           CLOSE PARMCTRL
           DISPLAY 'CORB0030 ACAO=' FS-PC-ACAO
               ' JOB=' FS-PC-JOBNAME
               ' DATA=' WS-DATA ' HORA=' WS-HORA
           IF FS-PC-RETORNO > 0
               DISPLAY 'RETORNO INFORMADO: ' FS-PC-RETORNO
               MOVE FS-PC-RETORNO TO WS-RETORNO
           END-IF
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       END PROGRAM CORB0030.

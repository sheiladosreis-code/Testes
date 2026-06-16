      *----------------------------------------------------------------*
      * PROGRAMA : CTAB0040                                            *
      * DESCRICAO: GERACAO DE EXTRATO DE CONTA CORRENTE               *
      * MODULO   : CTA - Conta Corrente                               *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTAB0040.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMEXT  ASSIGN TO PARMEXT
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.
           SELECT EXTRATO  ASSIGN TO EXTRATO
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-EXT.

       DATA DIVISION.
       FILE SECTION.
       FD PARMEXT
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMEXT.
           05 FS-PE-AGENCIA       PIC 9(4).
           05 FILLER              PIC X(1).
           05 FS-PE-CONTA         PIC 9(10).
           05 FILLER              PIC X(1).
           05 FS-PE-DATA-INI      PIC X(10).
           05 FILLER              PIC X(1).
           05 FS-PE-DATA-FIM      PIC X(10).
           05 FILLER              PIC X(43).

       FD EXTRATO
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-EXTRATO              PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-FS-EXT               PIC X(2) VALUE '00'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-AGENCIA              PIC S9(4) COMP-3.
       01 WS-CONTA                PIC S9(10) COMP-3.
       01 WS-DATA-INI             PIC X(10).
       01 WS-DATA-FIM             PIC X(10).
       01 WS-NOME-CLI             PIC X(60).
       01 WS-SALDO-ATUAL          PIC S9(13)V99 COMP-3.

       01 WS-LIN-CABEC.
           05 FILLER              PIC X(20) VALUE 'EXTRATO CONTA       '.
           05 WS-HC-AGENCIA       PIC 9(4).
           05 FILLER              PIC X(1)  VALUE '-'.
           05 WS-HC-CONTA         PIC 9(10).
           05 FILLER              PIC X(3)  VALUE '   '.
           05 WS-HC-NOME          PIC X(40).
           05 FILLER              PIC X(54).

       01 WS-LIN-DETALHE.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-LD-DATA          PIC X(10).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-LD-SEQ           PIC 9(9).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-LD-HIST          PIC X(40).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-LD-DC            PIC X(1).
           05 FILLER              PIC X(1)  VALUE ' '.
           05 WS-LD-VALOR         PIC ZZZ.ZZZ.ZZZ.ZZ9,99.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-LD-SALDO         PIC ZZZ.ZZZ.ZZZ.ZZ9,99-.
           05 FILLER              PIC X(6).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-LANC CURSOR FOR
               SELECT L.DAT_MOVIMENTO, L.SEQ_LANCAMENTO,
                      H.DSC_HISTORICO, L.IND_DEB_CRED,
                      L.VAL_LANCAMENTO, L.VAL_SALDO_APOS,
                      L.DSC_COMPLEMENTO
               FROM   CTA_LANCAMENTO L
               JOIN   CTA_HISTORICO  H
                   ON L.COD_HISTORICO = H.COD_HISTORICO
               WHERE  L.NUM_AGENCIA  = :WS-AGENCIA
               AND    L.NUM_CONTA    = :WS-CONTA
               AND    L.DAT_MOVIMENTO BETWEEN :WS-DATA-INI
                                          AND :WS-DATA-FIM
               ORDER BY L.DAT_MOVIMENTO, L.SEQ_LANCAMENTO
               WITH UR
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-INICIALIZAR
           PERFORM 2000-GERAR-EXTRATO
           PERFORM 9000-FINALIZAR
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       1000-INICIALIZAR.
           DISPLAY 'CTAB0040 - INICIO GERACAO EXTRATO'
           OPEN INPUT  PARMEXT
           OPEN OUTPUT EXTRATO
           READ PARMEXT
           MOVE FS-PE-AGENCIA  TO WS-AGENCIA
           MOVE FS-PE-CONTA    TO WS-CONTA
           MOVE FS-PE-DATA-INI TO WS-DATA-INI
           MOVE FS-PE-DATA-FIM TO WS-DATA-FIM
           CLOSE PARMEXT
           EXEC SQL
               SELECT NOM_CLIENTE, C.VAL_SALDO
               INTO  :WS-NOME-CLI, :WS-SALDO-ATUAL
               FROM  CAD_CLIENTE CL
               JOIN  CTA_CONTA   C ON CL.NUM_CLIENTE = C.NUM_CLIENTE
               WHERE C.NUM_AGENCIA = :WS-AGENCIA
               AND   C.NUM_CONTA   = :WS-CONTA
               WITH UR
           END-EXEC
           MOVE WS-AGENCIA    TO WS-HC-AGENCIA
           MOVE WS-CONTA      TO WS-HC-CONTA
           MOVE WS-NOME-CLI   TO WS-HC-NOME
           WRITE FS-EXTRATO FROM WS-LIN-CABEC
           EXEC SQL OPEN CUR-LANC END-EXEC.

       2000-GERAR-EXTRATO.
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-LANC
                   INTO :WS-LD-DATA, :WS-LD-SEQ,
                        :WS-LD-HIST, :WS-LD-DC,
                        :WS-LD-VALOR, :WS-LD-SALDO,
                        :WS-LD-HIST
               END-EXEC
               IF SQLCODE = 0
                   WRITE FS-EXTRATO FROM WS-LIN-DETALHE
               END-IF
           END-PERFORM.

       9000-FINALIZAR.
           EXEC SQL CLOSE CUR-LANC END-EXEC
           CLOSE EXTRATO
           DISPLAY 'CTAB0040 - FIM GERACAO EXTRATO'.

       END PROGRAM CTAB0040.

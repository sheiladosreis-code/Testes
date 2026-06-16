      *----------------------------------------------------------------*
      * PROGRAMA : CADB0050                                            *
      * DESCRICAO: DETECCAO DE DUPLICIDADE DE CPF/CNPJ                *
      * MODULO   : CAD - Cadastro                                      *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * LOGICA   : Verifica clientes com mesmo NUM_CPF_CNPJ em         *
      *            situacao 'A'. Gera relatorio de duplicatas.         *
      * REGRA    : RN-01 CPF/CNPJ unico por cliente ativo              *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CADB0050.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT RELDUP   ASSIGN TO RELDUP
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD RELDUP
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELDUP               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-DUPLIC            PIC 9(9) VALUE 0.

       01 WS-CPF-CNPJ             PIC S9(14) COMP-3.
       01 WS-QTDE                 PIC S9(9)  COMP-3.
       01 WS-NUM-CLI-1            PIC S9(11) COMP-3.
       01 WS-NUM-CLI-2            PIC S9(11) COMP-3.
       01 WS-NOME-1               PIC X(60).
       01 WS-NOME-2               PIC X(60).

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CPF           PIC 9(14).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CLI1          PIC 9(11).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-NOME1         PIC X(40).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CLI2          PIC 9(11).
           05 FILLER              PIC X(5).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-DUPLIC CURSOR FOR
               SELECT A.NUM_CPF_CNPJ, COUNT(*) AS QTDE
               FROM   CAD_CLIENTE A
               WHERE  A.IND_SITUACAO = 'A'
               GROUP BY A.NUM_CPF_CNPJ
               HAVING COUNT(*) > 1
               ORDER BY 1
               WITH UR
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CADB0050 - INICIO DETECCAO DUPLICIDADE CPF/CNPJ'
           OPEN OUTPUT RELDUP
           EXEC SQL OPEN CUR-DUPLIC END-EXEC
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-DUPLIC
                   INTO :WS-CPF-CNPJ, :WS-QTDE
               END-EXEC
               IF SQLCODE = 0
                   ADD 1 TO WS-CT-DUPLIC
                   MOVE WS-CPF-CNPJ TO WS-RL-CPF
                   WRITE FS-RELDUP FROM WS-REL-LINHA
                   IF WS-RETORNO < 4 THEN MOVE 4 TO WS-RETORNO
               END-IF
           END-PERFORM
           EXEC SQL CLOSE CUR-DUPLIC END-EXEC
           CLOSE RELDUP
           DISPLAY 'CADB0050 - FIM DUPLICIDADES=' WS-CT-DUPLIC
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       END PROGRAM CADB0050.

      *----------------------------------------------------------------*
      * PROGRAMA : CRTB0040                                            *
      * DESCRICAO: GERACAO DE COBRANCAS DE FATURAS VENCIDAS           *
      * MODULO   : CRT - Cartao de Credito                            *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * ENTRADAS : PARMCOB  - Data de referencia                       *
      * SAIDAS   : COBRANCA - Arquivo de cobrancas para despacho      *
      *            UPDATE em CRT_FATURA (IND_SITUACAO cobranca)        *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRTB0040.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMCOB  ASSIGN TO PARMCOB
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.
           SELECT COBRANCA ASSIGN TO COBRANC
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-COB.

       DATA DIVISION.
       FILE SECTION.
       FD PARMCOB
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMCOB.
           05 FS-CB-DATA-REF      PIC X(10).
           05 FILLER              PIC X(70).

       FD COBRANCA
           RECORDING MODE F
           RECORD CONTAINS 150 CHARACTERS.
       01 FS-COBRANCA.
           05 FS-CB-CARTAO        PIC 9(16).
           05 FS-CB-ANO-MES       PIC 9(6).
           05 FS-CB-TOTAL         PIC 9(13)V99.
           05 FS-CB-MINIMO        PIC 9(13)V99.
           05 FS-CB-VENCIMENTO    PIC X(10).
           05 FS-CB-NOME-CLI      PIC X(60).
           05 FS-CB-CPF           PIC 9(14).
           05 FILLER              PIC X(15).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-FS-COB               PIC X(2) VALUE '00'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-DATA-REF             PIC X(10).
       01 WS-CT-COBRANCAS         PIC 9(9) VALUE 0.
       01 WS-CT-COMMIT            PIC 9(5) VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 200.

       01 WS-FAT-CARTAO           PIC S9(16) COMP-3.
       01 WS-FAT-ANO-MES          PIC S9(6)  COMP-3.
       01 WS-FAT-TOTAL            PIC S9(13)V99 COMP-3.
       01 WS-FAT-MINIMO           PIC S9(13)V99 COMP-3.
       01 WS-FAT-VENC             PIC X(10).
       01 WS-CLI-NOME             PIC X(60).
       01 WS-CLI-CPF              PIC S9(14) COMP-3.

       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-COBR CURSOR FOR
               SELECT F.NUM_CARTAO, F.ANO_MES_REF,
                      F.VAL_TOTAL_FATURA, F.VAL_PAGAMENTO_MIN,
                      F.DAT_VENCIMENTO,
                      CL.NOM_CLIENTE, CL.NUM_CPF_CNPJ
               FROM   CRT_FATURA   F
               JOIN   CRT_CARTAO   C  ON F.NUM_CARTAO  = C.NUM_CARTAO
               JOIN   CAD_CLIENTE  CL ON C.NUM_CLIENTE = CL.NUM_CLIENTE
               WHERE  F.IND_SITUACAO = 'F'
               AND    F.VAL_PAGO     < F.VAL_PAGAMENTO_MIN
               AND    F.DAT_VENCIMENTO < :WS-DATA-REF
               ORDER  BY F.DAT_VENCIMENTO, F.NUM_CARTAO
               WITH UR
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CRTB0040 - INICIO GERACAO COBRANCAS'
           OPEN INPUT  PARMCOB
           OPEN OUTPUT COBRANCA
           READ PARMCOB
           MOVE FS-CB-DATA-REF TO WS-DATA-REF
           CLOSE PARMCOB
           DISPLAY 'DATA REFERENCIA: ' WS-DATA-REF
           EXEC SQL OPEN CUR-COBR END-EXEC
           PERFORM UNTIL SQLCODE = 100
               EXEC SQL
                   FETCH CUR-COBR
                   INTO :WS-FAT-CARTAO, :WS-FAT-ANO-MES,
                        :WS-FAT-TOTAL, :WS-FAT-MINIMO,
                        :WS-FAT-VENC,
                        :WS-CLI-NOME, :WS-CLI-CPF
               END-EXEC
               IF SQLCODE = 0
                   MOVE WS-FAT-CARTAO  TO FS-CB-CARTAO
                   MOVE WS-FAT-ANO-MES TO FS-CB-ANO-MES
                   MOVE WS-FAT-TOTAL   TO FS-CB-TOTAL
                   MOVE WS-FAT-MINIMO  TO FS-CB-MINIMO
                   MOVE WS-FAT-VENC    TO FS-CB-VENCIMENTO
                   MOVE WS-CLI-NOME    TO FS-CB-NOME-CLI
                   MOVE WS-CLI-CPF     TO FS-CB-CPF
                   WRITE FS-COBRANCA
                   ADD 1 TO WS-CT-COBRANCAS
                   ADD 1 TO WS-CT-COMMIT
                   IF WS-CT-COMMIT >= WS-LIM-COMMIT
                       EXEC SQL COMMIT END-EXEC
                       MOVE 0 TO WS-CT-COMMIT
                   END-IF
               END-IF
           END-PERFORM
           EXEC SQL CLOSE CUR-COBR END-EXEC
           EXEC SQL COMMIT END-EXEC
           CLOSE COBRANCA
           DISPLAY 'CRTB0040 - FIM COBRANCAS=' WS-CT-COBRANCAS
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       END PROGRAM CRTB0040.

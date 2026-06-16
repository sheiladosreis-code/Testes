      *----------------------------------------------------------------*
      * PROGRAMA : CADB0030                                            *
      * DESCRICAO: SEGMENTACAO EM LOTE DE CLIENTES                    *
      * MODULO   : CAD - Cadastro                                      *
      * TIPO     : B - Batch                                           *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * ENTRADAS : PARMSEG  - Regras de segmentacao por SYSIN          *
      *              Layout: COD_SEG_ATUAL COD_SEG_NOVO CRITERIO-SALDO *
      * SAIDAS   : UPDATE em CAD_CLIENTE                               *
      *            RELSEG   - Relatorio de clientes reclassificados    *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CADB0030.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PARMSEG  ASSIGN TO PARMSEG
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-PARM.
           SELECT RELSEG   ASSIGN TO RELSEG
                           ORGANIZATION IS SEQUENTIAL
                           FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD PARMSEG
           RECORDING MODE F
           RECORD CONTAINS 80 CHARACTERS.
       01 FS-PARMSEG.
           05 FS-PS-SEG-ATUAL     PIC X(2).
           05 FILLER              PIC X(1).
           05 FS-PS-SEG-NOVO      PIC X(2).
           05 FILLER              PIC X(1).
           05 FS-PS-SALDO-MIN     PIC 9(13)V99.
           05 FILLER              PIC X(60).

       FD RELSEG
           RECORDING MODE F
           RECORD CONTAINS 132 CHARACTERS.
       01 FS-RELSEG               PIC X(132).

       WORKING-STORAGE SECTION.
       01 WS-FS-PARM              PIC X(2) VALUE '00'.
       01 WS-FS-REL               PIC X(2) VALUE '00'.
       01 WS-FIM-PARM             PIC X(1) VALUE 'N'.
           88 FIM-PARMSEG                   VALUE 'S'.
       01 WS-RETORNO              PIC 9(4) VALUE 0.
       01 WS-CT-TOTAL             PIC 9(9) VALUE 0.
       01 WS-CT-ALTERADOS         PIC 9(9) VALUE 0.
       01 WS-CT-COMMIT            PIC 9(5) VALUE 0.
       01 WS-LIM-COMMIT           PIC 9(5) VALUE 500.

       01 WS-REL-LINHA.
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-CLIENTE       PIC 9(11).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-NOME          PIC X(40).
           05 FILLER              PIC X(2)  VALUE '  '.
           05 WS-RL-SEG-ANT       PIC X(2).
           05 FILLER              PIC X(4)  VALUE ' -> '.
           05 WS-RL-SEG-NOV       PIC X(2).
           05 FILLER              PIC X(67).

       EXEC SQL INCLUDE SQLCA END-EXEC.
       EXEC SQL INCLUDE DCLCADCLI END-EXEC.
       COPY CPYERRO.

           EXEC SQL
               DECLARE CUR-CLIENTES CURSOR FOR
               SELECT NUM_CLIENTE, NOM_CLIENTE, COD_SEGMENTO
               FROM   CAD_CLIENTE
               WHERE  IND_SITUACAO = 'A'
               ORDER  BY NUM_CLIENTE
               FOR UPDATE OF COD_SEGMENTO, DAT_ATUALIZACAO
           END-EXEC.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           DISPLAY 'CADB0030 - INICIO SEGMENTACAO CLIENTES'
           OPEN INPUT  PARMSEG
           OPEN OUTPUT RELSEG
           EXEC SQL OPEN CUR-CLIENTES END-EXEC
           PERFORM 2000-PROCESSAR UNTIL FIM-PARMSEG
           EXEC SQL CLOSE CUR-CLIENTES END-EXEC
           EXEC SQL COMMIT END-EXEC
           CLOSE PARMSEG
           CLOSE RELSEG
           DISPLAY 'CADB0030 - FIM SEGMENTACAO'
           DISPLAY 'TOTAL    : ' WS-CT-TOTAL
           DISPLAY 'ALTERADOS: ' WS-CT-ALTERADOS
           MOVE WS-RETORNO TO RETURN-CODE
           STOP RUN.

       2000-PROCESSAR.
           READ PARMSEG AT END MOVE 'S' TO WS-FIM-PARM END-READ
           IF FIM-PARMSEG GO TO 2000-FIM END-IF
      *-- Para cada regra de parm, atualizar clientes elegíveis
           EXEC SQL
               UPDATE CAD_CLIENTE
               SET    COD_SEGMENTO    = :FS-PS-SEG-NOVO,
                      DAT_ATUALIZACAO = CURRENT TIMESTAMP
               WHERE  COD_SEGMENTO   = :FS-PS-SEG-ATUAL
               AND    IND_SITUACAO   = 'A'
               AND    NUM_CLIENTE IN (
                   SELECT C.NUM_CLIENTE
                   FROM   CTA_CONTA C
                   WHERE  C.NUM_CLIENTE = CAD_CLIENTE.NUM_CLIENTE
                   AND    C.VAL_SALDO   >= :FS-PS-SALDO-MIN
               )
           END-EXEC
           IF SQLCODE = 0
               ADD SQLERRD(3) TO WS-CT-ALTERADOS
               ADD SQLERRD(3) TO WS-CT-TOTAL
               DISPLAY 'SEG ' FS-PS-SEG-ATUAL ' -> ' FS-PS-SEG-NOVO
                   ' ALTERADOS=' SQLERRD(3)
           ELSE IF SQLCODE NOT = 100
               MOVE 'CADB0030'         TO WS-ERR-PROGRAMA
               MOVE '2000-PROC'        TO WS-ERR-PARAGRAFO
               MOVE SQLCODE            TO WS-ERR-SQLCODE
               MOVE 8                  TO WS-ERR-SEVERITY
               MOVE 'ERRO UPDATE SEGMENTO' TO WS-ERR-MENSAGEM
               CALL 'CORS0900' USING WS-AREA-ERRO
               MOVE 8 TO WS-RETORNO
           END-IF
           ADD 1 TO WS-CT-COMMIT
           IF WS-CT-COMMIT >= WS-LIM-COMMIT
               EXEC SQL COMMIT END-EXEC
               MOVE 0 TO WS-CT-COMMIT
           END-IF.
       2000-FIM. EXIT.

       END PROGRAM CADB0030.

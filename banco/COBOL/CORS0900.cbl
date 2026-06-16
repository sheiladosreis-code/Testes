      *----------------------------------------------------------------*
      * PROGRAMA : CORS0900                                            *
      * DESCRICAO: SUB-ROTINA CORPORATIVA DE TRATAMENTO DE ERROS      *
      * MODULO   : COR - Corporativo                                   *
      * TIPO     : S - Sub-rotina (CALL/RETURN)                        *
      * COMPLEXIDADE: Baixa                                            *
      *                                                                *
      * INTERFACE:                                                      *
      *   ENTRADA : WS-AREA-ERRO (CPYERRO)                            *
      *   SAIDA   : Mensagem no SYSOUT / RC no WS-ERR-RETORNO         *
      *                                                                *
      * CHAMADA  : CALL 'CORS0900' USING WS-AREA-ERRO                 *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CORS0900.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01 WS-DATA-HORA.
           05 WS-DATA             PIC X(10).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-HORA             PIC X(8).

       01 WS-MSG-ERRO.
           05 WS-MSG-PREFIX       PIC X(20)
                                  VALUE '*** ERRO CORS0900 **'.
           05 WS-MSG-DETALHE      PIC X(100).

       LINKAGE SECTION.
       COPY CPYERRO.

       PROCEDURE DIVISION USING WS-AREA-ERRO.

       0000-PRINCIPAL.
           PERFORM 1000-OBTER-DATA-HORA
           PERFORM 2000-FORMATAR-MENSAGEM
           PERFORM 3000-ESCREVER-LOG
           PERFORM 4000-AVALIAR-SEVERITY
           GOBACK.

       1000-OBTER-DATA-HORA.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-DATA
           MOVE FUNCTION CURRENT-DATE(12:8) TO WS-HORA.

       2000-FORMATAR-MENSAGEM.
           STRING
               WS-DATA DELIMITED SIZE
               ' ' DELIMITED SIZE
               WS-HORA DELIMITED SIZE
               ' PGM=' DELIMITED SIZE
               WS-ERR-PROGRAMA DELIMITED SIZE
               ' PAR=' DELIMITED SIZE
               WS-ERR-PARAGRAFO DELIMITED SIZE
               ' SQL=' DELIMITED SIZE
               WS-ERR-SQLCODE DELIMITED SIZE
               ' SEV=' DELIMITED SIZE
               WS-ERR-SEVERITY DELIMITED SIZE
               ' MSG=' DELIMITED SIZE
               WS-ERR-MENSAGEM DELIMITED SIZE
           INTO WS-MSG-DETALHE
           END-STRING.

       3000-ESCREVER-LOG.
           DISPLAY WS-MSG-PREFIX
           DISPLAY WS-MSG-DETALHE.

       4000-AVALIAR-SEVERITY.
           EVALUATE WS-ERR-SEVERITY
               WHEN 0
                   MOVE 0  TO WS-ERR-RETORNO
               WHEN 4
                   MOVE 4  TO WS-ERR-RETORNO
               WHEN 8
                   MOVE 8  TO WS-ERR-RETORNO
               WHEN 12
                   MOVE 12 TO WS-ERR-RETORNO
                   DISPLAY '*** ABEND SOLICITADO - CORS0900 ***'
                   STOP RUN
               WHEN OTHER
                   MOVE 16 TO WS-ERR-RETORNO
           END-EVALUATE.

       END PROGRAM CORS0900.

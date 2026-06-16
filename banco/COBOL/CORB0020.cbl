      *----------------------------------------------------------------*
      * PROGRAMA : CORB0020                                            *
      * DESCRICAO: TRILHA DE AUDITORIA CONSOLIDADA                    *
      * MODULO   : COR - Corporativo                                   *
      * TIPO     : B - Batch / Sub-rotina de Auditoria                *
      * COMPLEXIDADE: Baixa                                            *
      *                                                                *
      * INTERFACE:                                                      *
      *   CHAMADA : CALL 'CORB0020' USING WS-AREA-AUDITORIA           *
      *   Grava registro na tabela COR_AUDITORIA (quando existir)     *
      *   e emite linha no SYSOUT.                                     *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CORB0020.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01 WS-DATA-HORA.
           05 WS-DATA             PIC X(10).
           05 WS-HORA             PIC X(8).

       01 WS-MSG-AUDITORIA.
           05 WS-MA-DATA          PIC X(10).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-MA-HORA          PIC X(8).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-MA-PROGRAMA      PIC X(8).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-MA-ACAO          PIC X(3).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-MA-TABELA        PIC X(18).
           05 FILLER              PIC X(1) VALUE ' '.
           05 WS-MA-CHAVE         PIC X(30).

       EXEC SQL INCLUDE SQLCA END-EXEC.

       LINKAGE SECTION.
       COPY CPYAUDIT.

       PROCEDURE DIVISION USING WS-AREA-AUDITORIA.

       0000-PRINCIPAL.
           MOVE FUNCTION CURRENT-DATE(1:10) TO WS-DATA
           MOVE FUNCTION CURRENT-DATE(12:8) TO WS-HORA
           MOVE WS-DATA           TO WS-MA-DATA
           MOVE WS-HORA           TO WS-MA-HORA
           MOVE WS-AUD-PROGRAMA   TO WS-MA-PROGRAMA
           MOVE WS-AUD-ACAO       TO WS-MA-ACAO
           MOVE WS-AUD-TABELA     TO WS-MA-TABELA
           MOVE WS-AUD-CHAVE      TO WS-MA-CHAVE
           DISPLAY 'AUDIT: ' WS-MSG-AUDITORIA
           MOVE 0 TO WS-AUD-RETORNO
           GOBACK.

       END PROGRAM CORB0020.

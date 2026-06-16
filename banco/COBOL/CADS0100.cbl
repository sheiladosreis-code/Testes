      *----------------------------------------------------------------*
      * PROGRAMA : CADS0100                                            *
      * DESCRICAO: SUB-ROTINA VALIDACAO DE CPF E CNPJ                 *
      * MODULO   : CAD - Cadastro                                      *
      * TIPO     : S - Sub-rotina (CALL/RETURN)                        *
      * COMPLEXIDADE: Media                                             *
      *                                                                *
      * INTERFACE:                                                      *
      *   ENTRADA : WS-DOCTO-TIPO  PIC X(1)  F=CPF J=CNPJ             *
      *             WS-DOCTO-NUMER PIC 9(14)                           *
      *   SAIDA   : WS-DOCTO-VALID PIC X(1)  S=Valido N=Invalido      *
      *                                                                *
      * CHAMADA  : CALL 'CADS0100' USING WS-DOCTO-TIPO                *
      *                                  WS-DOCTO-NUMER                *
      *                                  WS-DOCTO-VALID                *
      *----------------------------------------------------------------*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CADS0100.
       AUTHOR. SISTEMA BANCARIO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

      *-- Trabalho CPF
       01 WS-CPF-WORK.
           05 WS-CPF-DIG          PIC 9(1) OCCURS 11.
           05 WS-CPF-SOMA1        PIC 9(5).
           05 WS-CPF-SOMA2        PIC 9(5).
           05 WS-CPF-RESTO1       PIC 9(2).
           05 WS-CPF-RESTO2       PIC 9(2).
           05 WS-CPF-DV1         PIC 9(1).
           05 WS-CPF-DV2         PIC 9(1).
           05 WS-CPF-CALC        PIC 9(2).
           05 WS-CPF-IDX         PIC 9(2).

      *-- Trabalho CNPJ
       01 WS-CNPJ-WORK.
           05 WS-CNPJ-DIG         PIC 9(1) OCCURS 14.
           05 WS-CNPJ-SOMA1       PIC 9(6).
           05 WS-CNPJ-SOMA2       PIC 9(6).
           05 WS-CNPJ-RESTO1      PIC 9(2).
           05 WS-CNPJ-RESTO2      PIC 9(2).
           05 WS-CNPJ-DV1        PIC 9(1).
           05 WS-CNPJ-DV2        PIC 9(1).
           05 WS-CNPJ-PESO1      PIC 9(2) OCCURS 12.
           05 WS-CNPJ-PESO2      PIC 9(2) OCCURS 13.

       01 WS-TODOS-IGUAIS         PIC X(1) VALUE 'N'.

       LINKAGE SECTION.
       01 LS-DOCTO-TIPO           PIC X(1).
       01 LS-DOCTO-NUMER          PIC 9(14).
       01 LS-DOCTO-VALID          PIC X(1).

       PROCEDURE DIVISION USING LS-DOCTO-TIPO
                                 LS-DOCTO-NUMER
                                 LS-DOCTO-VALID.

       0000-PRINCIPAL.
           MOVE 'N' TO LS-DOCTO-VALID
           EVALUATE LS-DOCTO-TIPO
               WHEN 'F'
                   PERFORM 1000-VALIDAR-CPF
               WHEN 'J'
                   PERFORM 2000-VALIDAR-CNPJ
               WHEN OTHER
                   MOVE 'N' TO LS-DOCTO-VALID
           END-EVALUATE
           GOBACK.

      *----------------------------------------------------------------*
      * VALIDACAO DE CPF (11 digitos)                                  *
      * Algoritmo: multiplicadores 10..2 para 1o DV, 11..2 para 2o DV *
      *----------------------------------------------------------------*
       1000-VALIDAR-CPF.
      *-- Desdobrar digitos do CPF (11 primeiros da direita de 14)
           MOVE LS-DOCTO-NUMER(4:11) TO WS-CPF-WORK(1:11)

      *-- Verificar todos iguais (CPFs como 111.111.111-11 sao invalidos)
           MOVE 'S' TO WS-TODOS-IGUAIS
           PERFORM VARYING WS-CPF-IDX FROM 2 BY 1
                     UNTIL WS-CPF-IDX > 9
               IF WS-CPF-DIG(WS-CPF-IDX) NOT = WS-CPF-DIG(1)
                   MOVE 'N' TO WS-TODOS-IGUAIS
               END-IF
           END-PERFORM
           IF WS-TODOS-IGUAIS = 'S'
               MOVE 'N' TO LS-DOCTO-VALID
               GOBACK
           END-IF

      *-- Calcular 1o digito verificador
           MOVE 0 TO WS-CPF-SOMA1
           PERFORM VARYING WS-CPF-IDX FROM 1 BY 1
                     UNTIL WS-CPF-IDX > 9
               COMPUTE WS-CPF-CALC = WS-CPF-DIG(WS-CPF-IDX)
                                   * (11 - WS-CPF-IDX)
               ADD WS-CPF-CALC TO WS-CPF-SOMA1
           END-PERFORM
           COMPUTE WS-CPF-RESTO1 = FUNCTION MOD(WS-CPF-SOMA1, 11)
           IF WS-CPF-RESTO1 < 2
               MOVE 0 TO WS-CPF-DV1
           ELSE
               COMPUTE WS-CPF-DV1 = 11 - WS-CPF-RESTO1
           END-IF

      *-- Calcular 2o digito verificador
           MOVE 0 TO WS-CPF-SOMA2
           PERFORM VARYING WS-CPF-IDX FROM 1 BY 1
                     UNTIL WS-CPF-IDX > 10
               COMPUTE WS-CPF-CALC = WS-CPF-DIG(WS-CPF-IDX)
                                   * (12 - WS-CPF-IDX)
               ADD WS-CPF-CALC TO WS-CPF-SOMA2
           END-PERFORM
           COMPUTE WS-CPF-RESTO2 = FUNCTION MOD(WS-CPF-SOMA2, 11)
           IF WS-CPF-RESTO2 < 2
               MOVE 0 TO WS-CPF-DV2
           ELSE
               COMPUTE WS-CPF-DV2 = 11 - WS-CPF-RESTO2
           END-IF

      *-- Comparar com digitos informados
           IF WS-CPF-DV1 = WS-CPF-DIG(10)
           AND WS-CPF-DV2 = WS-CPF-DIG(11)
               MOVE 'S' TO LS-DOCTO-VALID
           ELSE
               MOVE 'N' TO LS-DOCTO-VALID
           END-IF.

      *----------------------------------------------------------------*
      * VALIDACAO DE CNPJ (14 digitos)                                 *
      *----------------------------------------------------------------*
       2000-VALIDAR-CNPJ.
      *-- Desdobrar digitos do CNPJ
           MOVE LS-DOCTO-NUMER TO WS-CNPJ-WORK(1:14)

      *-- Pesos para 1o DV: 5432987654321
           MOVE 5  TO WS-CNPJ-PESO1(1)
           MOVE 4  TO WS-CNPJ-PESO1(2)
           MOVE 3  TO WS-CNPJ-PESO1(3)
           MOVE 2  TO WS-CNPJ-PESO1(4)
           MOVE 9  TO WS-CNPJ-PESO1(5)
           MOVE 8  TO WS-CNPJ-PESO1(6)
           MOVE 7  TO WS-CNPJ-PESO1(7)
           MOVE 6  TO WS-CNPJ-PESO1(8)
           MOVE 5  TO WS-CNPJ-PESO1(9)
           MOVE 4  TO WS-CNPJ-PESO1(10)
           MOVE 3  TO WS-CNPJ-PESO1(11)
           MOVE 2  TO WS-CNPJ-PESO1(12)

      *-- Calcular 1o DV
           MOVE 0 TO WS-CNPJ-SOMA1
           PERFORM VARYING WS-CPF-IDX FROM 1 BY 1
                     UNTIL WS-CPF-IDX > 12
               COMPUTE WS-CNPJ-SOMA1 = WS-CNPJ-SOMA1
                   + (WS-CNPJ-DIG(WS-CPF-IDX) * WS-CNPJ-PESO1(WS-CPF-IDX))
           END-PERFORM
           COMPUTE WS-CNPJ-RESTO1 = FUNCTION MOD(WS-CNPJ-SOMA1, 11)
           IF WS-CNPJ-RESTO1 < 2
               MOVE 0 TO WS-CNPJ-DV1
           ELSE
               COMPUTE WS-CNPJ-DV1 = 11 - WS-CNPJ-RESTO1
           END-IF

      *-- Pesos para 2o DV: 65432987654321
           MOVE 6  TO WS-CNPJ-PESO2(1)
           MOVE 5  TO WS-CNPJ-PESO2(2)
           MOVE 4  TO WS-CNPJ-PESO2(3)
           MOVE 3  TO WS-CNPJ-PESO2(4)
           MOVE 2  TO WS-CNPJ-PESO2(5)
           MOVE 9  TO WS-CNPJ-PESO2(6)
           MOVE 8  TO WS-CNPJ-PESO2(7)
           MOVE 7  TO WS-CNPJ-PESO2(8)
           MOVE 6  TO WS-CNPJ-PESO2(9)
           MOVE 5  TO WS-CNPJ-PESO2(10)
           MOVE 4  TO WS-CNPJ-PESO2(11)
           MOVE 3  TO WS-CNPJ-PESO2(12)
           MOVE 2  TO WS-CNPJ-PESO2(13)

      *-- Calcular 2o DV
           MOVE 0 TO WS-CNPJ-SOMA2
           PERFORM VARYING WS-CPF-IDX FROM 1 BY 1
                     UNTIL WS-CPF-IDX > 13
               COMPUTE WS-CNPJ-SOMA2 = WS-CNPJ-SOMA2
                   + (WS-CNPJ-DIG(WS-CPF-IDX) * WS-CNPJ-PESO2(WS-CPF-IDX))
           END-PERFORM
           COMPUTE WS-CNPJ-RESTO2 = FUNCTION MOD(WS-CNPJ-SOMA2, 11)
           IF WS-CNPJ-RESTO2 < 2
               MOVE 0 TO WS-CNPJ-DV2
           ELSE
               COMPUTE WS-CNPJ-DV2 = 11 - WS-CNPJ-RESTO2
           END-IF

      *-- Comparar com digitos informados
           IF WS-CNPJ-DV1 = WS-CNPJ-DIG(13)
           AND WS-CNPJ-DV2 = WS-CNPJ-DIG(14)
               MOVE 'S' TO LS-DOCTO-VALID
           ELSE
               MOVE 'N' TO LS-DOCTO-VALID
           END-IF.

       END PROGRAM CADS0100.

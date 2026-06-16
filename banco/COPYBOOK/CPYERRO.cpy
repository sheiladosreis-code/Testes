      *----------------------------------------------------------------*
      * CPYERRO  - AREA DE COMUNICACAO DE ERROS                      *
      *            Utilizada por todos os programas batch             *
      *----------------------------------------------------------------*
       01 WS-AREA-ERRO.
           05 WS-ERR-SQLCODE      PIC S9(9)  COMP VALUE ZEROS.
           05 WS-ERR-PROGRAMA     PIC X(8)         VALUE SPACES.
           05 WS-ERR-PARAGRAFO    PIC X(30)        VALUE SPACES.
           05 WS-ERR-MENSAGEM     PIC X(80)        VALUE SPACES.
           05 WS-ERR-SEVERITY     PIC 9(2)         VALUE ZEROS.
               88 ERR-SEVERITY-OK              VALUE 0.
               88 ERR-SEVERITY-WARN            VALUE 4.
               88 ERR-SEVERITY-ERROR           VALUE 8.
               88 ERR-SEVERITY-ABEND           VALUE 12.
           05 WS-ERR-RETORNO      PIC 9(4)         VALUE ZEROS.
           05 WS-ERR-ACAO         PIC X(10)        VALUE SPACES.

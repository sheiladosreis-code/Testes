      *----------------------------------------------------------------*
      * CPYAUDIT - AREA DE AUDITORIA                                  *
      *            Utilizada pela sub-rotina CORB0020                 *
      *----------------------------------------------------------------*
       01 WS-AREA-AUDITORIA.
           05 WS-AUD-PROGRAMA     PIC X(8)   VALUE SPACES.
           05 WS-AUD-USUARIO      PIC X(8)   VALUE SPACES.
           05 WS-AUD-DATA         PIC X(10)  VALUE SPACES.
           05 WS-AUD-HORA         PIC X(8)   VALUE SPACES.
           05 WS-AUD-ACAO         PIC X(3)   VALUE SPACES.
               88 AUD-ACAO-INS               VALUE 'INS'.
               88 AUD-ACAO-UPD               VALUE 'UPD'.
               88 AUD-ACAO-DEL               VALUE 'DEL'.
               88 AUD-ACAO-SEL               VALUE 'SEL'.
           05 WS-AUD-TABELA       PIC X(18)  VALUE SPACES.
           05 WS-AUD-CHAVE        PIC X(30)  VALUE SPACES.
           05 WS-AUD-RETORNO      PIC 9(4)   VALUE ZEROS.

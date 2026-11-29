       IDENTIFICATION DIVISION.
       PROGRAM-ID.  CLIENTES.
      *********************************
      * OBJETIVO:  SISTEMA DE GESTAO DE CLIENTES
      * AUTHOR  :  REGINALDO JUNIOR 
      * DATA    :  25/11/2026 
      *********************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT RELATO ASSIGN TO
             'C:\CURSOLOGICA\CURSOLOGICAVSCODE\RELATO.TXT'
             ORGANIZATION IS LINE SEQUENTIAL.

           SELECT SENHAS ASSIGN TO
             'C:\CURSOLOGICA\CURSOLOGICAVSCODE\ACESSO.DAT'
             ORGANIZATION IS LINE SEQUENTIAL
             FILE STATUS IS SENHAS-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD RELATO.
       01 RELATO-REG PIC X(75).
       01 RELATO-COLUNAS REDEFINES RELATO-REG.
          05 RELATO-CPF PIC X(14).
          05 FILLER PIC X(1).
          05 RELATO-CNPJ PIC X(18).
          05 FILLER PIC X(1).
          05 RELATO-NOME PIC X(30).
          05 FILLER PIC X(11).
       01 RELATO-CONTATOS REDEFINES RELATO-REG.
          05 RELATO-EMAIL PIC X(40).
          05 FILLER PIC X(2).
          05 RELATO-FIXO PIC X(15).
          05 FILLER PIC X(2).
          05 RELATO-CELULAR PIC X(16).

       FD SENHAS.
       01 SENHAS-REG PIC X(20).


       WORKING-STORAGE SECTION.
       77 WRK-OPCAO       PIC X(1).
       77 WRK-MODULO      PIC X(25).
       77 WRK-CABECALHO-MODULO PIC X(25).
       77 WRK-MODULO-TAMANHO PIC 9(03) COMP-5.
       77 WRK-MODULO-INICIO PIC 9(03) COMP-5.
       77 WRK-DATA-TEMP PIC X(10).
       77 WRK-TECLA       PIC X(1).
       77 SENHAS-STATUS   PIC X(02).
       77 WRK-DB-STATUS   PIC S9(9) COMP-5.
       77 WRK-MSGERRO     PIC X(30).
       77 WRK-CONTALINHA  PIC 9(03).
       77 WRK-QTREGISTROS PIC 9(05) VALUE 0.
       77 WRK-MSG-RELATORIO PIC X(30).
       77 MYSQL-HOST      PIC X(32) VALUE 'localhost'.
       77 MYSQL-PORTA     PIC X(05) VALUE '3306'.
       77 MYSQL-BANCO     PIC X(32) VALUE 'clientes_db'.
       77 MYSQL-USUARIO   PIC X(32) VALUE 'root'.
       77 MYSQL-SENHA     PIC X(128).
       77 WRK-DB-ERRO     PIC X(80).
       77 WRK-SENHA-ATUAL PIC X(20).
       77 WRK-SENHA-ENTRADA PIC X(20).
       77 WRK-SENHA-NOVA PIC X(20).
       77 WRK-SENHA-CONFIRMA PIC X(20).
       77 WRK-AUTENTICADO PIC X VALUE 'N'.
       77 WRK-MASK-ENTRADA PIC X(18).
       77 WRK-MASK-SAIDA PIC X(18).
       77 WRK-MASK-DIGITOS PIC X(14).
       77 WRK-MASK-CONTADOR PIC 9(02) COMP.
       77 WRK-MASK-INDICE PIC 9(02) COMP.
       77 WRK-MASK-VALIDO PIC X.
       77 WRK-CPF-ORIGINAL PIC X(14).
       77 WRK-FIXO-DDD PIC X(2).
       77 WRK-FIXO-INICIO PIC X(4).
       77 WRK-FIXO-FIM PIC X(4).
       77 WRK-CELULAR-DDD PIC X(2).
       77 WRK-CELULAR-INICIO PIC X(5).
       77 WRK-CELULAR-FIM PIC X(4).
       77 WRK-CELULAR-DDD-ORIGINAL PIC X(2).
       77 WRK-CELULAR-INICIO-ORIGINAL PIC X(5).
       77 WRK-CELULAR-FIM-ORIGINAL PIC X(4).
       77 WRK-CELULAR-MUDOU PIC X.
       77 WRK-TEL-DIGITOS PIC X(15).
       77 WRK-TEL-CONTADOR PIC 9(02) COMP.
       77 WRK-TEL-INDICE PIC 9(02) COMP.
       77 WRK-TEL-VALIDO PIC X.

       01 CLIENTES-REG.
            05 CLIENTES-CPF     PIC X(14).
            05 CLIENTES-CNPJ    PIC X(18).
            05 CLIENTES-DATA-NASCIMENTO PIC X(10).
            05 CLIENTES-NOME-FANTASIA PIC X(100).
            05 CLIENTES-RAZAO-SOCIAL PIC X(150).
            05 CLIENTES-DATA-ABERTURA PIC X(10).
            05 CLIENTES-TELEFONE-LEGADO PIC X(20).
            05 CLIENTES-FONE-FIXO PIC X(15).
            05 CLIENTES-CELULAR PIC X(15).
            05 CLIENTES-NOME     PIC X(100).
            05 CLIENTES-EMAIL    PIC X(40).
            05 CLIENTES-RES-RUA PIC X(40).
            05 CLIENTES-RES-BAIRRO PIC X(30).
            05 CLIENTES-RES-CIDADE PIC X(30).
            05 CLIENTES-RES-ESTADO PIC X(02).
            05 CLIENTES-COM-RUA PIC X(40).
            05 CLIENTES-COM-BAIRRO PIC X(30).
            05 CLIENTES-COM-CIDADE PIC X(30).
            05 CLIENTES-COM-ESTADO PIC X(02).

       01 WRK-RELATORIO-PAGINA.
            05 WRK-RELATORIO-LINHA OCCURS 5 TIMES.
               10 WRK-REL-CPF   PIC X(14).
               10 WRK-REL-CNPJ  PIC X(18).
               10 WRK-REL-NOME  PIC X(30).
               10 WRK-REL-EMAIL PIC X(40).
               10 WRK-REL-FIXO  PIC X(15).
               10 WRK-REL-CELULAR PIC X(16).
       77 WRK-REL-CPF-FORMAT PIC X(14).
       77 WRK-REL-CNPJ-FORMAT PIC X(18).
       77 WRK-REL-FIXO-FORMAT PIC X(15).
       77 WRK-REL-CELULAR-FORMAT PIC X(16).
       77 WRK-REL-DIGITOS PIC X(15).
       77 WRK-REL-DIGITOS-QT PIC 9(02) COMP.
       77 WRK-REL-INDICE PIC 9(02) COMP.
       01 WRK-DOCUMENTO PIC X(18).

       SCREEN SECTION.
       01 TELA.
            05 LIMPA-TELA.
                10 BLANK SCREEN.
                10 LINE 01 COLUMN 01 PIC X(128)
                   BACKGROUND-COLOR 3.
                10 LINE 01 COLUMN 55 PIC X(19)
                   BACKGROUND-COLOR 3 FOREGROUND-COLOR 0
                   FROM 'SISTEMA DE CLIENTES'.
                10 LINE 02 COLUMN 01 PIC X(128)
                   BACKGROUND-COLOR 1.
                10 LINE 02 COLUMN 52 PIC X(25)
                   BACKGROUND-COLOR 1 FROM WRK-CABECALHO-MODULO.
       01 TELA-MENU.
            05 LINE 07 COLUMN 15 VALUE '1 - INCLUIR'.
            05 LINE 08 COLUMN 15 VALUE '2 - CONSULTAR'.
            05 LINE 09 COLUMN 15 VALUE '3 - ALTERAR'.
            05 LINE 10 COLUMN 15 VALUE '4 - EXCLUIR'.
            05 LINE 11 COLUMN 15 VALUE '5 - RELATORIO EM TELA'.
            05 LINE 12 COLUMN 15 VALUE '6 - RELATORIO EM DISCO'.
            05 LINE 13 COLUMN 15 VALUE '7 - ALTERAR SENHA'.
            05 LINE 14 COLUMN 15 VALUE 'X - SAIDA'.
            05 LINE 15 COLUMN 15 VALUE 'OPCAO......: ' .
            05 LINE 15 COLUMN 28 USING WRK-OPCAO.

       01 TELA-RELATORIO.
            05 LINE 04 COLUMN 01 VALUE 'RELATORIO DE CLIENTES'.
            05 LINE 06 COLUMN 01 VALUE 'CPF'.
            05 LINE 06 COLUMN 16 VALUE 'CNPJ'.
            05 LINE 06 COLUMN 35 VALUE 'NOME'.
            05 LINE 06 COLUMN 61 VALUE 'E-MAIL'.
            05 LINE 06 COLUMN 87 VALUE 'TEL. FIXO'.
            05 LINE 06 COLUMN 101 VALUE 'TEL. CELULAR'.
            05 LINE 08 COLUMN 01 PIC X(14)
               FROM WRK-REL-CPF(1).
            05 LINE 08 COLUMN 16 PIC X(18)
               FROM WRK-REL-CNPJ(1).
            05 LINE 08 COLUMN 35 PIC X(25)
               FROM WRK-REL-NOME(1).
            05 LINE 08 COLUMN 61 PIC X(25)
               FROM WRK-REL-EMAIL(1).
            05 LINE 08 COLUMN 87 PIC X(13)
               FROM WRK-REL-FIXO(1).
            05 LINE 08 COLUMN 101 PIC X(16)
               FROM WRK-REL-CELULAR(1).
            05 LINE 09 COLUMN 01 PIC X(14)
               FROM WRK-REL-CPF(2).
            05 LINE 09 COLUMN 16 PIC X(18)
               FROM WRK-REL-CNPJ(2).
            05 LINE 09 COLUMN 35 PIC X(25)
               FROM WRK-REL-NOME(2).
            05 LINE 09 COLUMN 61 PIC X(25)
               FROM WRK-REL-EMAIL(2).
            05 LINE 09 COLUMN 87 PIC X(13)
               FROM WRK-REL-FIXO(2).
            05 LINE 09 COLUMN 101 PIC X(16)
               FROM WRK-REL-CELULAR(2).
            05 LINE 10 COLUMN 01 PIC X(14)
               FROM WRK-REL-CPF(3).
            05 LINE 10 COLUMN 16 PIC X(18)
               FROM WRK-REL-CNPJ(3).
            05 LINE 10 COLUMN 35 PIC X(25)
               FROM WRK-REL-NOME(3).
            05 LINE 10 COLUMN 61 PIC X(25)
               FROM WRK-REL-EMAIL(3).
            05 LINE 10 COLUMN 87 PIC X(13)
               FROM WRK-REL-FIXO(3).
            05 LINE 10 COLUMN 101 PIC X(16)
               FROM WRK-REL-CELULAR(3).
            05 LINE 11 COLUMN 01 PIC X(14)
               FROM WRK-REL-CPF(4).
            05 LINE 11 COLUMN 16 PIC X(18)
               FROM WRK-REL-CNPJ(4).
            05 LINE 11 COLUMN 35 PIC X(25)
               FROM WRK-REL-NOME(4).
            05 LINE 11 COLUMN 61 PIC X(25)
               FROM WRK-REL-EMAIL(4).
            05 LINE 11 COLUMN 87 PIC X(13)
               FROM WRK-REL-FIXO(4).
            05 LINE 11 COLUMN 101 PIC X(16)
               FROM WRK-REL-CELULAR(4).
            05 LINE 12 COLUMN 01 PIC X(14)
               FROM WRK-REL-CPF(5).
            05 LINE 12 COLUMN 16 PIC X(18)
               FROM WRK-REL-CNPJ(5).
            05 LINE 12 COLUMN 35 PIC X(25)
               FROM WRK-REL-NOME(5).
            05 LINE 12 COLUMN 61 PIC X(25)
               FROM WRK-REL-EMAIL(5).
            05 LINE 12 COLUMN 87 PIC X(13)
               FROM WRK-REL-FIXO(5).
            05 LINE 12 COLUMN 101 PIC X(16)
               FROM WRK-REL-CELULAR(5).
            05 LINE 14 COLUMN 10 PIC X(30)
               FROM WRK-MSG-RELATORIO.

       01 TELA-SENHA-MYSQL.
            05 LINE 04 COLUMN 10 VALUE 'SENHA DO MYSQL: '.
            05 LINE 04 COLUMN 26 PIC X(128)
               USING MYSQL-SENHA SECURE.

       01 TELA-SENHA-ACESSO.
            05 LINE 04 COLUMN 10 VALUE 'SENHA DE ACESSO: '.
            05 LINE 04 COLUMN 27 PIC X(20)
               USING WRK-SENHA-ENTRADA SECURE.

       01 TELA-AVISO-ACESSO.
            05 LINE 03 COLUMN 10 PIC X(50)
               FROM WRK-MSGERRO.
            05 LINE 04 COLUMN 10
               VALUE 'PRESSIONE ENTER PARA CONTINUAR: '.
            05 COLUMN PLUS 1 PIC X(1) USING WRK-TECLA.

       01 TELA-REGISTRO.
            05 SS-DADOS.
               10 LINE 06 COLUMN 10
                  VALUE 'NASCIMENTO (DD/MM/YYYY):'.
               10 COLUMN PLUS 1 PIC X(2)
                  USING CLIENTES-DATA-NASCIMENTO(1:2) AUTO.
               10 COLUMN PLUS 1 VALUE '/'.
               10 COLUMN PLUS 1 PIC X(2)
                  USING CLIENTES-DATA-NASCIMENTO(4:2) AUTO.
               10 COLUMN PLUS 1 VALUE '/'.
               10 COLUMN PLUS 1 PIC X(4)
                  USING CLIENTES-DATA-NASCIMENTO(7:4) AUTO.
               10 LINE 06 COLUMN 60 VALUE 'NOME FANTASIA:'.
               10 COLUMN PLUS 1 PIC X(40)
                  USING CLIENTES-NOME-FANTASIA.
               10 LINE 07 COLUMN 10 VALUE 'NOME EMPRESARIAL:'.
               10 COLUMN PLUS 1 PIC X(50)
                  USING CLIENTES-RAZAO-SOCIAL.
               10 LINE 07 COLUMN 80 VALUE 'ABERTURA (DD/MM/YYYY):'.
               10 COLUMN PLUS 1 PIC X(2)
                  USING CLIENTES-DATA-ABERTURA(1:2) AUTO.
               10 COLUMN PLUS 1 VALUE '/'.
               10 COLUMN PLUS 1 PIC X(2)
                  USING CLIENTES-DATA-ABERTURA(4:2) AUTO.
               10 COLUMN PLUS 1 VALUE '/'.
               10 COLUMN PLUS 1 PIC X(4)
                  USING CLIENTES-DATA-ABERTURA(7:4) AUTO.
               10 LINE 08 COLUMN 10
                  VALUE 'TELEFONE FIXO (OPCIONAL):'.
               10 COLUMN PLUS 1 VALUE '('.
               10 COLUMN PLUS 1 PIC X(2)
                  USING WRK-FIXO-DDD AUTO.
               10 COLUMN PLUS 1 VALUE ')'.
               10 COLUMN PLUS 1 PIC X(4)
                  USING WRK-FIXO-INICIO AUTO.
               10 COLUMN PLUS 1 VALUE '-'.
               10 COLUMN PLUS 1 PIC X(4)
                  USING WRK-FIXO-FIM AUTO.
               10 LINE 08 COLUMN 60 VALUE 'CELULAR (OPCIONAL):'.
               10 COLUMN PLUS 1 VALUE '('.
               10 COLUMN PLUS 1 PIC X(2)
                  USING WRK-CELULAR-DDD AUTO.
               10 COLUMN PLUS 1 VALUE ')'.
               10 COLUMN PLUS 1 PIC X(5)
                  USING WRK-CELULAR-INICIO AUTO.
               10 COLUMN PLUS 1 VALUE '-'.
               10 COLUMN PLUS 1 PIC X(4)
                  USING WRK-CELULAR-FIM AUTO.
               10 LINE 09 COLUMN 10 VALUE 'NOME..........:'.
               10 COLUMN PLUS 1 PIC X(90)
                  USING CLIENTES-NOME(1:90).
               10 LINE 10 COLUMN 10 VALUE 'EMAIL.........:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-EMAIL.
               10 LINE 10 COLUMN 70 VALUE 'TELEFONE ANTIGO:'.
               10 COLUMN PLUS 1 PIC X(20)
                  FROM CLIENTES-TELEFONE-LEGADO.
               10 LINE 11 COLUMN 10 VALUE 'ENDERECO RESIDENCIAL'.
               10 LINE 12 COLUMN 10 VALUE 'RES. RUA......:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-RES-RUA.
               10 LINE 13 COLUMN 10 VALUE 'RES. BAIRRO...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-RES-BAIRRO.
               10 LINE 14 COLUMN 10 VALUE 'RES. CIDADE...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-RES-CIDADE.
               10 LINE 15 COLUMN 10 VALUE 'RES. ESTADO...:'.
               10 COLUMN PLUS 1 PIC X(02)
                  USING CLIENTES-RES-ESTADO.
               10 LINE 16 COLUMN 10 VALUE 'ENDERECO COMERCIAL'.
               10 LINE 17 COLUMN 10 VALUE 'COM. RUA......:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-COM-RUA.
               10 LINE 18 COLUMN 10 VALUE 'COM. BAIRRO...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-COM-BAIRRO.
               10 LINE 19 COLUMN 10 VALUE 'COM. CIDADE...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-COM-CIDADE.
               10 LINE 20 COLUMN 10 VALUE 'COM. ESTADO...:'.
               10 COLUMN PLUS 1 PIC X(02)
                  USING CLIENTES-COM-ESTADO.
       01 TELA-CPF.
            05 LINE 04 COLUMN 10 VALUE 'CPF...........:'.
            05 COLUMN PLUS 1 PIC X(14) USING CLIENTES-CPF.
       01 TELA-CNPJ.
            05 LINE 05 COLUMN 10 VALUE 'CNPJ (OPCIONAL):'.
            05 COLUMN PLUS 1 PIC X(18) USING CLIENTES-CNPJ.
       01 TELA-DOCUMENTO.
            05 LINE 10 COLUMN 10 VALUE 'CPF/CNPJ OU FONE ANTIGO: '.
            05 COLUMN PLUS 1 PIC X(18) USING WRK-DOCUMENTO.
       01 MOSTRA-ERRO.
             02 MSG-ERRO.
               10 LINE 27 COLUMN 01 ERASE EOL
                             BACKGROUND-COLOR 3.
               10 LINE 27 COLUMN 10 PIC X(30)
                             BACKGROUND-COLOR 3
                             FROM WRK-MSGERRO.
               10 COLUMN PLUS 2 PIC X(01)
                             BACKGROUND-COLOR 3
                             USING WRK-TECLA.


       PROCEDURE DIVISION.
       0001-PRINCIPAL SECTION.
            PERFORM 1050-INICIALIZAR-SENHA.
            PERFORM 1060-AUTENTICAR
              UNTIL WRK-AUTENTICADO = 'S'.
            PERFORM 1070-CONECTAR-MYSQL.
            PERFORM 1100-MONTATELA.
            PERFORM 2000-PROCESSAR UNTIL WRK-OPCAO = 'X'.
            PERFORM 3000-FINALIZAR.
            STOP RUN.

       1050-INICIALIZAR-SENHA.
            OPEN INPUT SENHAS
            EVALUATE SENHAS-STATUS
              WHEN '35'
                OPEN OUTPUT SENHAS
                IF SENHAS-STATUS = '00'
                    MOVE 'CLIENTES' TO SENHAS-REG
                    WRITE SENHAS-REG
                    IF SENHAS-STATUS = '00'
                        MOVE SENHAS-REG TO WRK-SENHA-ATUAL
                    ELSE
                        DISPLAY 'ERRO AO GRAVAR SENHA PADRAO'
                        CLOSE SENHAS
                        STOP RUN
                    END-IF
                    CLOSE SENHAS
                ELSE
                    DISPLAY 'ERRO AO CRIAR ARQUIVO DE SENHA'
                    STOP RUN
                END-IF
              WHEN '00'
                READ SENHAS
                IF SENHAS-STATUS = '00'
                    MOVE SENHAS-REG TO WRK-SENHA-ATUAL
                ELSE
                    DISPLAY 'ERRO AO LER ARQUIVO DE SENHA'
                    CLOSE SENHAS
                    STOP RUN
                END-IF
                CLOSE SENHAS
              WHEN OTHER
                DISPLAY 'ERRO AO ABRIR ARQUIVO DE SENHA'
                STOP RUN
            END-EVALUATE.

       1060-AUTENTICAR.
            MOVE 'ACESSO AO SISTEMA' TO WRK-MODULO.
            PERFORM 1090-EXIBIR-TELA.
            MOVE SPACES TO WRK-SENHA-ENTRADA.
            DISPLAY TELA-SENHA-ACESSO.
            ACCEPT TELA-SENHA-ACESSO.
            IF WRK-SENHA-ENTRADA = WRK-SENHA-ATUAL
                MOVE 'S' TO WRK-AUTENTICADO
                IF WRK-SENHA-ATUAL = 'CLIENTES'
                    MOVE 'RECOMENDAMOS TROCAR A SENHA' TO
                      WRK-MSGERRO
                    MOVE SPACE TO WRK-TECLA
                    DISPLAY TELA-AVISO-ACESSO
                    ACCEPT TELA-AVISO-ACESSO
                END-IF
            ELSE
                MOVE 'SENHA INCORRETA' TO WRK-MSGERRO
                MOVE SPACE TO WRK-TECLA
                DISPLAY TELA-AVISO-ACESSO
                ACCEPT TELA-AVISO-ACESSO
            END-IF.

       1070-CONECTAR-MYSQL.
            MOVE 'ACESSO MYSQL' TO WRK-MODULO
            PERFORM 1090-EXIBIR-TELA
            MOVE SPACES TO MYSQL-SENHA
            DISPLAY TELA-SENHA-MYSQL
            ACCEPT TELA-SENHA-MYSQL
            CALL "mysql_connect"
              USING BY REFERENCE MYSQL-HOST
                               MYSQL-PORTA
                               MYSQL-BANCO
                               MYSQL-USUARIO
                               MYSQL-SENHA
              RETURNING WRK-DB-STATUS
            MOVE SPACES TO MYSQL-SENHA
            IF WRK-DB-STATUS NOT = 0
                CALL "mysql_get_error"
                  USING BY REFERENCE WRK-DB-ERRO
                DISPLAY 'ERRO MYSQL: ' WRK-DB-ERRO
                DISPLAY 'PRESSIONE ENTER PARA FECHAR.'
                ACCEPT WRK-TECLA
                CALL "mysql_disconnect"
                STOP RUN
            END-IF.

       1090-EXIBIR-TELA.
            MOVE SPACES TO WRK-CABECALHO-MODULO.
            COMPUTE WRK-MODULO-TAMANHO =
              FUNCTION LENGTH(FUNCTION TRIM(WRK-MODULO)).
            IF WRK-MODULO-TAMANHO > 0
                COMPUTE WRK-MODULO-INICIO =
                  ((25 - WRK-MODULO-TAMANHO) / 2) + 1
                MOVE WRK-MODULO(1:WRK-MODULO-TAMANHO)
                  TO WRK-CABECALHO-MODULO
                    (WRK-MODULO-INICIO:WRK-MODULO-TAMANHO)
            END-IF
            DISPLAY TELA.

       1100-MONTATELA.
            MOVE 0 TO WRK-QTREGISTROS.
            PERFORM 1090-EXIBIR-TELA.
            ACCEPT TELA-MENU.
            MOVE FUNCTION UPPER-CASE(WRK-OPCAO) TO WRK-OPCAO.

       2000-PROCESSAR.
            MOVE SPACES TO CLIENTES-NOME CLIENTES-EMAIL WRK-MSGERRO.
            EVALUATE WRK-OPCAO
              WHEN 1
               PERFORM 5000-INCLUIR
              WHEN 2
                PERFORM 6000-CONSULTAR
              WHEN 3
                PERFORM 7000-ALTERAR
              WHEN 4
                PERFORM 8000-EXCLUIR
              WHEN 5
                PERFORM 9000-RELATORIOTELA
              WHEN 6
                PERFORM 9100-RELATORIODISCO
              WHEN '7'
                PERFORM 9200-ALTERAR-SENHA
              WHEN OTHER
                IF WRK-OPCAO NOT EQUAL 'X'
                    DISPLAY 'ENTRE COM OPCAO CORRETA'
                END-IF
            END-EVALUATE.
              PERFORM 1100-MONTATELA.



       3000-FINALIZAR.
             CALL "mysql_disconnect".

       9300-ERRO-MYSQL.
             CALL "mysql_get_error"
               USING BY REFERENCE WRK-DB-ERRO
             DISPLAY 'ERRO MYSQL: ' WRK-DB-ERRO
             MOVE 'ERRO NA OPERACAO MYSQL' TO WRK-MSGERRO
             ACCEPT MOSTRA-ERRO.

       9200-ALTERAR-SENHA.
             MOVE 'MODULO - ALTERAR SENHA' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             DISPLAY 'SENHA ATUAL: '.
             MOVE SPACES TO WRK-SENHA-ENTRADA.
             ACCEPT WRK-SENHA-ENTRADA
             IF WRK-SENHA-ENTRADA = WRK-SENHA-ATUAL
                 DISPLAY 'NOVA SENHA (ATE 20): '
                 MOVE SPACES TO WRK-SENHA-NOVA
                 ACCEPT WRK-SENHA-NOVA
                 DISPLAY 'CONFIRME A NOVA SENHA: '
                 MOVE SPACES TO WRK-SENHA-CONFIRMA
                 ACCEPT WRK-SENHA-CONFIRMA
                 IF WRK-SENHA-NOVA = SPACES
                     MOVE 'SENHA NAO PODE SER VAZIA' TO WRK-MSGERRO
                 ELSE
                   IF WRK-SENHA-NOVA NOT = WRK-SENHA-CONFIRMA
                     MOVE 'SENHAS NAO CONFEREM' TO WRK-MSGERRO
                   ELSE
                     OPEN OUTPUT SENHAS
                     IF SENHAS-STATUS = '00'
                         MOVE WRK-SENHA-NOVA TO SENHAS-REG
                         WRITE SENHAS-REG
                         IF SENHAS-STATUS = '00'
                             MOVE WRK-SENHA-NOVA TO WRK-SENHA-ATUAL
                             MOVE 'SENHA ALTERADA' TO WRK-MSGERRO
                         ELSE
                             MOVE 'ERRO AO GRAVAR SENHA' TO
                               WRK-MSGERRO
                         END-IF
                         CLOSE SENHAS
                     ELSE
                         MOVE 'ERRO AO ABRIR ARQUIVO DE SENHA'
                           TO WRK-MSGERRO
                     END-IF
                   END-IF
                 END-IF
             ELSE
                 MOVE 'SENHA ATUAL INCORRETA' TO WRK-MSGERRO
             END-IF.
             ACCEPT MOSTRA-ERRO.



       5000-INCLUIR.
             MOVE 'MODULO - INCLUSAO ' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             INITIALIZE CLIENTES-REG.
             INITIALIZE WRK-FIXO-DDD WRK-FIXO-INICIO WRK-FIXO-FIM
                        WRK-CELULAR-DDD
                        WRK-CELULAR-INICIO
                        WRK-CELULAR-FIM
                        WRK-CELULAR-DDD-ORIGINAL
                        WRK-CELULAR-INICIO-ORIGINAL
                        WRK-CELULAR-FIM-ORIGINAL.
             ACCEPT TELA-CPF.
             MOVE CLIENTES-CPF TO WRK-MASK-ENTRADA.
             PERFORM 5100-MASCARAR-DOCUMENTO.
             MOVE WRK-MASK-SAIDA TO CLIENTES-CPF.
             DISPLAY TELA-CPF.
             ACCEPT TELA-CNPJ.
             MOVE CLIENTES-CNPJ TO WRK-MASK-ENTRADA.
             PERFORM 5100-MASCARAR-DOCUMENTO.
             MOVE WRK-MASK-SAIDA TO CLIENTES-CNPJ.
             DISPLAY TELA-CNPJ.
             MOVE 'N' TO WRK-TEL-VALIDO
             PERFORM UNTIL WRK-TEL-VALIDO = 'S'
                 ACCEPT TELA-REGISTRO
                 PERFORM 5180-TELEFONES-PARA-DADOS
                 IF WRK-TEL-VALIDO = 'N'
                     MOVE 'TELEFONE: NUMEROS INVALIDOS'
                       TO WRK-MSGERRO
                     ACCEPT MOSTRA-ERRO
                 END-IF
             END-PERFORM
             PERFORM 5150-DATAS-PARA-MYSQL.
             CALL "mysql_insert"
               USING BY REFERENCE CLIENTES-CPF
                                CLIENTES-CNPJ
                                CLIENTES-DATA-NASCIMENTO
                                CLIENTES-NOME-FANTASIA
                                CLIENTES-RAZAO-SOCIAL
                                CLIENTES-DATA-ABERTURA
                                CLIENTES-FONE-FIXO
                                CLIENTES-CELULAR
                                CLIENTES-NOME
                                CLIENTES-EMAIL
                                CLIENTES-RES-RUA
                                CLIENTES-RES-BAIRRO
                                CLIENTES-RES-CIDADE
                                CLIENTES-RES-ESTADO
                                CLIENTES-COM-RUA
                                CLIENTES-COM-BAIRRO
                                CLIENTES-COM-CIDADE
                                CLIENTES-COM-ESTADO
               RETURNING WRK-DB-STATUS
             EVALUATE WRK-DB-STATUS
               WHEN 0
                 MOVE 'CLIENTE INCLUIDO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN 1
                 MOVE 'CPF/CNPJ JA CADASTRADO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN 2
                 MOVE 'CPF INVALIDO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN 3
                 MOVE 'CNPJ INVALIDO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN OTHER
                 PERFORM 9300-ERRO-MYSQL
             END-EVALUATE.

       5100-MASCARAR-DOCUMENTO.
             MOVE SPACES TO WRK-MASK-SAIDA WRK-MASK-DIGITOS.
             MOVE 0 TO WRK-MASK-CONTADOR.
             MOVE 'S' TO WRK-MASK-VALIDO.
             PERFORM VARYING WRK-MASK-INDICE FROM 1 BY 1
               UNTIL WRK-MASK-INDICE > 18
                 IF WRK-MASK-ENTRADA(WRK-MASK-INDICE:1) IS NUMERIC
                     ADD 1 TO WRK-MASK-CONTADOR
                     IF WRK-MASK-CONTADOR <= 14
                         MOVE WRK-MASK-ENTRADA(WRK-MASK-INDICE:1)
                           TO WRK-MASK-DIGITOS(WRK-MASK-CONTADOR:1)
                     ELSE
                         MOVE 'N' TO WRK-MASK-VALIDO
                     END-IF
                 ELSE
                     IF WRK-MASK-ENTRADA(WRK-MASK-INDICE:1) NOT = SPACE
                       AND WRK-MASK-ENTRADA(WRK-MASK-INDICE:1) NOT = '.'
                       AND WRK-MASK-ENTRADA(WRK-MASK-INDICE:1) NOT = '-'
                       AND WRK-MASK-ENTRADA(WRK-MASK-INDICE:1) NOT = '/'
                         MOVE 'N' TO WRK-MASK-VALIDO
                     END-IF
                 END-IF
             END-PERFORM
             IF WRK-MASK-VALIDO = 'S'
                 EVALUATE WRK-MASK-CONTADOR
                   WHEN 11
                     STRING WRK-MASK-DIGITOS(1:3) '.'
                            WRK-MASK-DIGITOS(4:3) '.'
                            WRK-MASK-DIGITOS(7:3) '-'
                            WRK-MASK-DIGITOS(10:2)
                       INTO WRK-MASK-SAIDA
                     END-STRING
                   WHEN 14
                     STRING WRK-MASK-DIGITOS(1:2) '.'
                            WRK-MASK-DIGITOS(3:3) '.'
                            WRK-MASK-DIGITOS(6:3) '/'
                            WRK-MASK-DIGITOS(9:4) '-'
                            WRK-MASK-DIGITOS(13:2)
                       INTO WRK-MASK-SAIDA
                     END-STRING
                   WHEN OTHER
                     MOVE WRK-MASK-ENTRADA TO WRK-MASK-SAIDA
                 END-EVALUATE
             ELSE
                 MOVE WRK-MASK-ENTRADA TO WRK-MASK-SAIDA
             END-IF.

       5150-DATAS-PARA-MYSQL.
             IF CLIENTES-DATA-NASCIMENTO(1:2) IS NUMERIC
               AND CLIENTES-DATA-NASCIMENTO(4:2) IS NUMERIC
               AND CLIENTES-DATA-NASCIMENTO(7:4) IS NUMERIC
                 MOVE '/' TO CLIENTES-DATA-NASCIMENTO(3:1)
                 MOVE '/' TO CLIENTES-DATA-NASCIMENTO(6:1)
             END-IF
             IF CLIENTES-DATA-NASCIMENTO(3:1) = '/'
               AND CLIENTES-DATA-NASCIMENTO(6:1) = '/'
                 MOVE CLIENTES-DATA-NASCIMENTO TO WRK-DATA-TEMP
                 MOVE WRK-DATA-TEMP(7:4)
                   TO CLIENTES-DATA-NASCIMENTO(1:4)
                 MOVE '-' TO CLIENTES-DATA-NASCIMENTO(5:1)
                 MOVE WRK-DATA-TEMP(4:2)
                   TO CLIENTES-DATA-NASCIMENTO(6:2)
                 MOVE '-' TO CLIENTES-DATA-NASCIMENTO(8:1)
                 MOVE WRK-DATA-TEMP(1:2)
                   TO CLIENTES-DATA-NASCIMENTO(9:2)
             END-IF
             IF CLIENTES-DATA-ABERTURA(1:2) IS NUMERIC
               AND CLIENTES-DATA-ABERTURA(4:2) IS NUMERIC
               AND CLIENTES-DATA-ABERTURA(7:4) IS NUMERIC
                 MOVE '/' TO CLIENTES-DATA-ABERTURA(3:1)
                 MOVE '/' TO CLIENTES-DATA-ABERTURA(6:1)
             END-IF
             IF CLIENTES-DATA-ABERTURA(3:1) = '/'
               AND CLIENTES-DATA-ABERTURA(6:1) = '/'
                 MOVE CLIENTES-DATA-ABERTURA TO WRK-DATA-TEMP
                 MOVE WRK-DATA-TEMP(7:4)
                   TO CLIENTES-DATA-ABERTURA(1:4)
                 MOVE '-' TO CLIENTES-DATA-ABERTURA(5:1)
                 MOVE WRK-DATA-TEMP(4:2)
                   TO CLIENTES-DATA-ABERTURA(6:2)
                 MOVE '-' TO CLIENTES-DATA-ABERTURA(8:1)
                 MOVE WRK-DATA-TEMP(1:2)
                   TO CLIENTES-DATA-ABERTURA(9:2)
             END-IF.

       5160-DATAS-PARA-TELA.
             IF CLIENTES-DATA-NASCIMENTO(5:1) = '-'
               AND CLIENTES-DATA-NASCIMENTO(8:1) = '-'
                 MOVE CLIENTES-DATA-NASCIMENTO TO WRK-DATA-TEMP
                 MOVE WRK-DATA-TEMP(9:2)
                   TO CLIENTES-DATA-NASCIMENTO(1:2)
                 MOVE '/' TO CLIENTES-DATA-NASCIMENTO(3:1)
                 MOVE WRK-DATA-TEMP(6:2)
                   TO CLIENTES-DATA-NASCIMENTO(4:2)
                 MOVE '/' TO CLIENTES-DATA-NASCIMENTO(6:1)
                 MOVE WRK-DATA-TEMP(1:4)
                   TO CLIENTES-DATA-NASCIMENTO(7:4)
             END-IF
             IF CLIENTES-DATA-ABERTURA(5:1) = '-'
               AND CLIENTES-DATA-ABERTURA(8:1) = '-'
                 MOVE CLIENTES-DATA-ABERTURA TO WRK-DATA-TEMP
                 MOVE WRK-DATA-TEMP(9:2)
                   TO CLIENTES-DATA-ABERTURA(1:2)
                 MOVE '/' TO CLIENTES-DATA-ABERTURA(3:1)
                 MOVE WRK-DATA-TEMP(6:2)
                   TO CLIENTES-DATA-ABERTURA(4:2)
                 MOVE '/' TO CLIENTES-DATA-ABERTURA(6:1)
                 MOVE WRK-DATA-TEMP(1:4)
                   TO CLIENTES-DATA-ABERTURA(7:4)
             END-IF.

       5170-TELEFONES-PARA-TELA.
             INITIALIZE WRK-FIXO-DDD WRK-FIXO-INICIO WRK-FIXO-FIM
                        WRK-CELULAR-DDD
                        WRK-CELULAR-INICIO
                        WRK-CELULAR-FIM WRK-TEL-DIGITOS
                        WRK-CELULAR-DDD-ORIGINAL
                        WRK-CELULAR-INICIO-ORIGINAL
                        WRK-CELULAR-FIM-ORIGINAL.
             MOVE 0 TO WRK-TEL-CONTADOR
             PERFORM VARYING WRK-TEL-INDICE FROM 1 BY 1
               UNTIL WRK-TEL-INDICE > 15
                 IF CLIENTES-FONE-FIXO(WRK-TEL-INDICE:1) IS NUMERIC
                     ADD 1 TO WRK-TEL-CONTADOR
                     MOVE CLIENTES-FONE-FIXO(WRK-TEL-INDICE:1)
                       TO WRK-TEL-DIGITOS(WRK-TEL-CONTADOR:1)
                 END-IF
             END-PERFORM
             EVALUATE WRK-TEL-CONTADOR
               WHEN 10
                 MOVE WRK-TEL-DIGITOS(1:2) TO WRK-FIXO-DDD
                 MOVE WRK-TEL-DIGITOS(3:4) TO WRK-FIXO-INICIO
                 MOVE WRK-TEL-DIGITOS(7:4) TO WRK-FIXO-FIM
               WHEN 1 THRU 8
                 MOVE WRK-TEL-DIGITOS(1:4) TO WRK-FIXO-INICIO
                 MOVE WRK-TEL-DIGITOS(5:4) TO WRK-FIXO-FIM
             END-EVALUATE
             MOVE SPACES TO WRK-TEL-DIGITOS
             MOVE 0 TO WRK-TEL-CONTADOR
             PERFORM VARYING WRK-TEL-INDICE FROM 1 BY 1
               UNTIL WRK-TEL-INDICE > 15
                 IF CLIENTES-CELULAR(WRK-TEL-INDICE:1) IS NUMERIC
                     ADD 1 TO WRK-TEL-CONTADOR
                     MOVE CLIENTES-CELULAR(WRK-TEL-INDICE:1)
                       TO WRK-TEL-DIGITOS(WRK-TEL-CONTADOR:1)
                 END-IF
             END-PERFORM
             IF WRK-TEL-CONTADOR = 13
                 MOVE WRK-TEL-DIGITOS(1:2) TO WRK-CELULAR-DDD
                 MOVE WRK-TEL-DIGITOS(3:5)
                   TO WRK-CELULAR-INICIO
                 MOVE WRK-TEL-DIGITOS(10:4) TO WRK-CELULAR-FIM
             ELSE
                 IF WRK-TEL-CONTADOR = 11
                     MOVE WRK-TEL-DIGITOS(1:2) TO WRK-CELULAR-DDD
                     MOVE WRK-TEL-DIGITOS(3:5)
                       TO WRK-CELULAR-INICIO
                     MOVE WRK-TEL-DIGITOS(8:4) TO WRK-CELULAR-FIM
                 ELSE
                   IF WRK-TEL-CONTADOR = 9
                     MOVE WRK-TEL-DIGITOS(1:5)
                       TO WRK-CELULAR-INICIO
                     MOVE WRK-TEL-DIGITOS(6:4) TO WRK-CELULAR-FIM
                   ELSE
                     IF WRK-TEL-CONTADOR = 7
                       MOVE WRK-TEL-DIGITOS(1:5)
                         TO WRK-CELULAR-INICIO
                       MOVE WRK-TEL-DIGITOS(6:4)
                         TO WRK-CELULAR-FIM
                     END-IF
                   END-IF
                 END-IF
             END-IF.
             MOVE WRK-CELULAR-DDD TO WRK-CELULAR-DDD-ORIGINAL
             MOVE WRK-CELULAR-INICIO TO
               WRK-CELULAR-INICIO-ORIGINAL
             MOVE WRK-CELULAR-FIM TO WRK-CELULAR-FIM-ORIGINAL.

       5180-TELEFONES-PARA-DADOS.
             MOVE 'S' TO WRK-TEL-VALIDO
             MOVE 'N' TO WRK-CELULAR-MUDOU
             IF WRK-CELULAR-DDD NOT =
                 WRK-CELULAR-DDD-ORIGINAL
               OR WRK-CELULAR-INICIO NOT =
                 WRK-CELULAR-INICIO-ORIGINAL
               OR WRK-CELULAR-FIM NOT =
                 WRK-CELULAR-FIM-ORIGINAL
                 MOVE 'S' TO WRK-CELULAR-MUDOU
             END-IF
             IF WRK-FIXO-DDD NOT = SPACES
               AND WRK-FIXO-DDD IS NOT NUMERIC
                 MOVE 'N' TO WRK-TEL-VALIDO
             END-IF
             IF WRK-FIXO-INICIO NOT = SPACES
               AND WRK-FIXO-INICIO IS NOT NUMERIC
                 MOVE 'N' TO WRK-TEL-VALIDO
             END-IF
             IF WRK-FIXO-FIM NOT = SPACES
               AND WRK-FIXO-FIM IS NOT NUMERIC
                 MOVE 'N' TO WRK-TEL-VALIDO
             END-IF
             IF WRK-FIXO-DDD NOT = SPACES
               AND WRK-FIXO-INICIO = SPACES
               AND WRK-FIXO-FIM = SPACES
                 MOVE 'N' TO WRK-TEL-VALIDO
             END-IF
             IF WRK-CELULAR-MUDOU = 'S'
                 IF WRK-CELULAR-DDD NOT = SPACES
                   AND WRK-CELULAR-DDD IS NOT NUMERIC
                     MOVE 'N' TO WRK-TEL-VALIDO
                 END-IF
                 IF WRK-CELULAR-INICIO NOT = SPACES
                   AND WRK-CELULAR-INICIO IS NOT NUMERIC
                     MOVE 'N' TO WRK-TEL-VALIDO
                 END-IF
                 IF WRK-CELULAR-FIM NOT = SPACES
                   AND WRK-CELULAR-FIM IS NOT NUMERIC
                     MOVE 'N' TO WRK-TEL-VALIDO
                 END-IF
                 IF WRK-CELULAR-DDD NOT = SPACES
                   AND WRK-CELULAR-INICIO = SPACES
                   AND WRK-CELULAR-FIM = SPACES
                     MOVE 'N' TO WRK-TEL-VALIDO
                 END-IF
             END-IF
             IF WRK-TEL-VALIDO = 'S'
                 MOVE SPACES TO CLIENTES-FONE-FIXO
                 IF WRK-FIXO-INICIO NOT = SPACES
                   OR WRK-FIXO-FIM NOT = SPACES
                     IF WRK-FIXO-DDD NOT = SPACES
                         STRING WRK-FIXO-DDD DELIMITED BY SIZE
                                WRK-FIXO-INICIO DELIMITED BY SPACE
                                WRK-FIXO-FIM DELIMITED BY SPACE
                           INTO CLIENTES-FONE-FIXO
                         END-STRING
                     ELSE
                         STRING WRK-FIXO-INICIO DELIMITED BY SPACE
                                WRK-FIXO-FIM DELIMITED BY SPACE
                           INTO CLIENTES-FONE-FIXO
                         END-STRING
                     END-IF
                 END-IF
                 IF WRK-CELULAR-MUDOU = 'S'
                     MOVE SPACES TO CLIENTES-CELULAR
                     IF WRK-CELULAR-INICIO NOT = SPACES
                       OR WRK-CELULAR-FIM NOT = SPACES
                         IF WRK-CELULAR-DDD NOT = SPACES
                             STRING WRK-CELULAR-DDD DELIMITED BY SIZE
                                    WRK-CELULAR-INICIO
                                      DELIMITED BY SPACE
                                    WRK-CELULAR-FIM DELIMITED BY SPACE
                               INTO CLIENTES-CELULAR
                             END-STRING
                         ELSE
                             STRING WRK-CELULAR-INICIO
                                      DELIMITED BY SPACE
                                    WRK-CELULAR-FIM DELIMITED BY SPACE
                               INTO CLIENTES-CELULAR
                             END-STRING
                         END-IF
                     END-IF
                 END-IF
             END-IF.

       6000-CONSULTAR.
             MOVE 'MODULO - CONSULTA ' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             INITIALIZE CLIENTES-REG WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             ACCEPT TELA-DOCUMENTO.
             MOVE WRK-DOCUMENTO TO WRK-MASK-ENTRADA.
             PERFORM 5100-MASCARAR-DOCUMENTO.
             MOVE WRK-MASK-SAIDA TO WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             CALL "mysql_find"
               USING BY REFERENCE WRK-DOCUMENTO
                                CLIENTES-CPF
                                CLIENTES-CNPJ
                                CLIENTES-DATA-NASCIMENTO
                                CLIENTES-NOME-FANTASIA
                                CLIENTES-RAZAO-SOCIAL
                                CLIENTES-DATA-ABERTURA
                                CLIENTES-TELEFONE-LEGADO
                                CLIENTES-FONE-FIXO
                                CLIENTES-CELULAR
                                CLIENTES-NOME
                                CLIENTES-EMAIL
                                CLIENTES-RES-RUA
                                CLIENTES-RES-BAIRRO
                                CLIENTES-RES-CIDADE
                                CLIENTES-RES-ESTADO
                                CLIENTES-COM-RUA
                                CLIENTES-COM-BAIRRO
                                CLIENTES-COM-CIDADE
                                CLIENTES-COM-ESTADO
               RETURNING WRK-DB-STATUS
             EVALUATE WRK-DB-STATUS
               WHEN 0
                 MOVE CLIENTES-CPF TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CPF
                 MOVE CLIENTES-CNPJ TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CNPJ
                 PERFORM 5160-DATAS-PARA-TELA
                 PERFORM 5170-TELEFONES-PARA-TELA
                 MOVE '--  ENCONTRADO  --' TO WRK-MSGERRO
                 DISPLAY TELA-CPF
                 DISPLAY TELA-CNPJ
                 DISPLAY TELA-REGISTRO
                 ACCEPT MOSTRA-ERRO
               WHEN 1
                 MOVE 'NAO ENCONTRADO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN OTHER
                 PERFORM 9300-ERRO-MYSQL
             END-EVALUATE.

       7000-ALTERAR.
             MOVE 'MODULO - ALTERAR ' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             INITIALIZE CLIENTES-REG WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             ACCEPT TELA-DOCUMENTO.
             MOVE WRK-DOCUMENTO TO WRK-MASK-ENTRADA.
             PERFORM 5100-MASCARAR-DOCUMENTO.
             MOVE WRK-MASK-SAIDA TO WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             CALL "mysql_find"
               USING BY REFERENCE WRK-DOCUMENTO
                                CLIENTES-CPF
                                CLIENTES-CNPJ
                                CLIENTES-DATA-NASCIMENTO
                                CLIENTES-NOME-FANTASIA
                                CLIENTES-RAZAO-SOCIAL
                                CLIENTES-DATA-ABERTURA
                                CLIENTES-TELEFONE-LEGADO
                                CLIENTES-FONE-FIXO
                                CLIENTES-CELULAR
                                CLIENTES-NOME
                                CLIENTES-EMAIL
                                CLIENTES-RES-RUA
                                CLIENTES-RES-BAIRRO
                                CLIENTES-RES-CIDADE
                                CLIENTES-RES-ESTADO
                                CLIENTES-COM-RUA
                                CLIENTES-COM-BAIRRO
                                CLIENTES-COM-CIDADE
                                CLIENTES-COM-ESTADO
               RETURNING WRK-DB-STATUS
             EVALUATE WRK-DB-STATUS
               WHEN 0
                 MOVE CLIENTES-CPF TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CPF
                 MOVE CLIENTES-CNPJ TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CNPJ
                 PERFORM 5160-DATAS-PARA-TELA
                 PERFORM 5170-TELEFONES-PARA-TELA
                 DISPLAY TELA-CPF
                 DISPLAY TELA-CNPJ
                 DISPLAY TELA-REGISTRO
                 MOVE CLIENTES-CPF TO WRK-CPF-ORIGINAL
                 ACCEPT TELA-CPF
                 MOVE CLIENTES-CPF TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CPF
                 DISPLAY TELA-CPF
                 ACCEPT TELA-CNPJ
                 MOVE CLIENTES-CNPJ TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CNPJ
                 DISPLAY TELA-CNPJ
                 MOVE 'N' TO WRK-TEL-VALIDO
                 PERFORM UNTIL WRK-TEL-VALIDO = 'S'
                     ACCEPT TELA-REGISTRO
                     PERFORM 5180-TELEFONES-PARA-DADOS
                     IF WRK-TEL-VALIDO = 'N'
                         MOVE 'TELEFONE: NUMEROS INVALIDOS'
                           TO WRK-MSGERRO
                         ACCEPT MOSTRA-ERRO
                     END-IF
                 END-PERFORM
                 PERFORM 5150-DATAS-PARA-MYSQL
                 MOVE SPACES TO WRK-TECLA
                 MOVE 'CONFIRMAR (S/N)?' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
                 MOVE FUNCTION UPPER-CASE(WRK-TECLA) TO WRK-TECLA
                 IF WRK-TECLA = 'S'
                     CALL "mysql_update"
                       USING BY REFERENCE WRK-DOCUMENTO
                                        WRK-CPF-ORIGINAL
                                        CLIENTES-CPF
                                        CLIENTES-CNPJ
                                        CLIENTES-DATA-NASCIMENTO
                                        CLIENTES-NOME-FANTASIA
                                        CLIENTES-RAZAO-SOCIAL
                                        CLIENTES-DATA-ABERTURA
                                        CLIENTES-FONE-FIXO
                                        CLIENTES-CELULAR
                                        CLIENTES-NOME
                                        CLIENTES-EMAIL
                                        CLIENTES-RES-RUA
                                        CLIENTES-RES-BAIRRO
                                        CLIENTES-RES-CIDADE
                                        CLIENTES-RES-ESTADO
                                        CLIENTES-COM-RUA
                                        CLIENTES-COM-BAIRRO
                                        CLIENTES-COM-CIDADE
                                        CLIENTES-COM-ESTADO
                       RETURNING WRK-DB-STATUS
                     IF WRK-DB-STATUS = 0
                         MOVE 'REGISTRO ALTERADO' TO WRK-MSGERRO
                         ACCEPT MOSTRA-ERRO
                     ELSE
                       IF WRK-DB-STATUS = 1
                         MOVE 'CPF/CNPJ JA CADASTRADO' TO WRK-MSGERRO
                         ACCEPT MOSTRA-ERRO
                       ELSE
                         IF WRK-DB-STATUS = 2
                           MOVE 'CPF INVALIDO' TO WRK-MSGERRO
                           ACCEPT MOSTRA-ERRO
                         ELSE
                           IF WRK-DB-STATUS = 3
                             MOVE 'CNPJ INVALIDO' TO WRK-MSGERRO
                             ACCEPT MOSTRA-ERRO
                           ELSE
                             PERFORM 9300-ERRO-MYSQL
                           END-IF
                         END-IF
                       END-IF
                     END-IF
                 ELSE
                     MOVE 'ALTERACAO CANCELADA' TO WRK-MSGERRO
                     ACCEPT MOSTRA-ERRO
                 END-IF
               WHEN 1
                 MOVE 'REGISTRO NAO ENCONTRADO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN OTHER
                 PERFORM 9300-ERRO-MYSQL
             END-EVALUATE.

       8000-EXCLUIR.
             MOVE 'MODULO - EXCLUSAO ' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             INITIALIZE CLIENTES-REG WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             ACCEPT TELA-DOCUMENTO.
             MOVE WRK-DOCUMENTO TO WRK-MASK-ENTRADA.
             PERFORM 5100-MASCARAR-DOCUMENTO.
             MOVE WRK-MASK-SAIDA TO WRK-DOCUMENTO.
             DISPLAY TELA-DOCUMENTO.
             CALL "mysql_find"
               USING BY REFERENCE WRK-DOCUMENTO
                                CLIENTES-CPF
                                CLIENTES-CNPJ
                                CLIENTES-DATA-NASCIMENTO
                                CLIENTES-NOME-FANTASIA
                                CLIENTES-RAZAO-SOCIAL
                                CLIENTES-DATA-ABERTURA
                                CLIENTES-TELEFONE-LEGADO
                                CLIENTES-FONE-FIXO
                                CLIENTES-CELULAR
                                CLIENTES-NOME
                                CLIENTES-EMAIL
                                CLIENTES-RES-RUA
                                CLIENTES-RES-BAIRRO
                                CLIENTES-RES-CIDADE
                                CLIENTES-RES-ESTADO
                                CLIENTES-COM-RUA
                                CLIENTES-COM-BAIRRO
                                CLIENTES-COM-CIDADE
                                CLIENTES-COM-ESTADO
               RETURNING WRK-DB-STATUS
             EVALUATE WRK-DB-STATUS
               WHEN 0
                 MOVE CLIENTES-CPF TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CPF
                 MOVE CLIENTES-CNPJ TO WRK-MASK-ENTRADA
                 PERFORM 5100-MASCARAR-DOCUMENTO
                 MOVE WRK-MASK-SAIDA TO CLIENTES-CNPJ
                 PERFORM 5160-DATAS-PARA-TELA
                 DISPLAY TELA-CPF
                 DISPLAY TELA-CNPJ
                 DISPLAY TELA-REGISTRO
                 MOVE 'CONFIRMA EXCLUSAO (S/N)?' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
                 MOVE FUNCTION UPPER-CASE(WRK-TECLA) TO WRK-TECLA
                 IF WRK-TECLA = 'S'
                     CALL "mysql_delete"
                       USING BY REFERENCE WRK-DOCUMENTO
                                        CLIENTES-CPF
                       RETURNING WRK-DB-STATUS
                     IF WRK-DB-STATUS = 0
                         MOVE 'REGISTRO EXCLUIDO' TO WRK-MSGERRO
                         ACCEPT MOSTRA-ERRO
                     ELSE
                       IF WRK-DB-STATUS = 1
                         MOVE 'REGISTRO JA REMOVIDO' TO WRK-MSGERRO
                         ACCEPT MOSTRA-ERRO
                       ELSE
                         PERFORM 9300-ERRO-MYSQL
                       END-IF
                     END-IF
                 ELSE
                     MOVE 'EXCLUSAO CANCELADA' TO WRK-MSGERRO
                     ACCEPT MOSTRA-ERRO
                 END-IF
               WHEN 1
                 MOVE 'REGISTRO NAO ENCONTRADO' TO WRK-MSGERRO
                 ACCEPT MOSTRA-ERRO
               WHEN OTHER
                 PERFORM 9300-ERRO-MYSQL
             END-EVALUATE.


       9000-RELATORIOTELA.
             MOVE 'MODULO - RELATORIO ' TO WRK-MODULO.
             MOVE 0 TO WRK-QTREGISTROS WRK-CONTALINHA.
             INITIALIZE WRK-RELATORIO-PAGINA.
             CALL "mysql_list_start" RETURNING WRK-DB-STATUS
             IF WRK-DB-STATUS = 0
                 PERFORM UNTIL WRK-DB-STATUS NOT = 0
                     CALL "mysql_list_next"
                       USING BY REFERENCE CLIENTES-CPF
                                        CLIENTES-CNPJ
                                        CLIENTES-TELEFONE-LEGADO
                                        CLIENTES-FONE-FIXO
                                        CLIENTES-CELULAR
                                        CLIENTES-NOME
                                        CLIENTES-EMAIL
                                        CLIENTES-RES-RUA
                                        CLIENTES-RES-BAIRRO
                                        CLIENTES-RES-CIDADE
                                        CLIENTES-RES-ESTADO
                                        CLIENTES-COM-RUA
                                        CLIENTES-COM-BAIRRO
                                        CLIENTES-COM-CIDADE
                                        CLIENTES-COM-ESTADO
                       RETURNING WRK-DB-STATUS
                     IF WRK-DB-STATUS = 0
                         ADD 1 TO WRK-QTREGISTROS
                         ADD 1 TO WRK-CONTALINHA
                         PERFORM 9150-FORMATAR-RELATORIO
                         MOVE WRK-REL-CPF-FORMAT TO
                           WRK-REL-CPF(WRK-CONTALINHA)
                         MOVE WRK-REL-CNPJ-FORMAT TO
                           WRK-REL-CNPJ(WRK-CONTALINHA)
                         MOVE CLIENTES-NOME TO
                           WRK-REL-NOME(WRK-CONTALINHA)
                         MOVE CLIENTES-EMAIL TO
                           WRK-REL-EMAIL(WRK-CONTALINHA)
                         MOVE WRK-REL-FIXO-FORMAT TO
                           WRK-REL-FIXO(WRK-CONTALINHA)
                         MOVE WRK-REL-CELULAR-FORMAT TO
                           WRK-REL-CELULAR(WRK-CONTALINHA)
                         IF WRK-CONTALINHA = 5
                             PERFORM 9010-EXIBIR-PAGINA
                         END-IF
                     END-IF
                 END-PERFORM
                 IF WRK-CONTALINHA > 0
                     PERFORM 9010-EXIBIR-PAGINA
                 END-IF
             END-IF
             CALL "mysql_list_close"
             IF WRK-DB-STATUS = -1
                 PERFORM 9300-ERRO-MYSQL
             ELSE
                 IF WRK-QTREGISTROS = 0
                     MOVE 'NENHUM CLIENTE CADASTRADO' TO
                       WRK-MSG-RELATORIO
                     PERFORM 1090-EXIBIR-TELA
                     DISPLAY TELA-RELATORIO
                 END-IF
                 MOVE 'REGISTROS LIDOS ' TO WRK-MSGERRO
                 MOVE WRK-QTREGISTROS TO WRK-MSGERRO(17:05)
                 ACCEPT MOSTRA-ERRO
             END-IF.

       9010-EXIBIR-PAGINA.
             MOVE SPACES TO WRK-MSG-RELATORIO
             PERFORM 1090-EXIBIR-TELA
             DISPLAY TELA-RELATORIO
             MOVE 'PRESSIONE UMA TECLA' TO WRK-MSGERRO
             ACCEPT MOSTRA-ERRO
             INITIALIZE WRK-RELATORIO-PAGINA
             MOVE 0 TO WRK-CONTALINHA
             MOVE SPACES TO WRK-MSGERRO.

       9150-FORMATAR-RELATORIO.
             MOVE SPACES TO WRK-REL-CPF-FORMAT
                            WRK-REL-CNPJ-FORMAT
                            WRK-REL-FIXO-FORMAT
                            WRK-REL-CELULAR-FORMAT
                            WRK-REL-DIGITOS.
             IF CLIENTES-CPF(1:11) IS NUMERIC
                 STRING CLIENTES-CPF(1:3) '.'
                        CLIENTES-CPF(4:3) '.'
                        CLIENTES-CPF(7:3) '-'
                        CLIENTES-CPF(10:2)
                   INTO WRK-REL-CPF-FORMAT
                 END-STRING
             ELSE
                 MOVE CLIENTES-CPF(1:14) TO WRK-REL-CPF-FORMAT
             END-IF
             IF CLIENTES-CNPJ(1:14) IS NUMERIC
                 STRING CLIENTES-CNPJ(1:2) '.'
                        CLIENTES-CNPJ(3:3) '.'
                        CLIENTES-CNPJ(6:3) '/'
                        CLIENTES-CNPJ(9:4) '-'
                        CLIENTES-CNPJ(13:2)
                   INTO WRK-REL-CNPJ-FORMAT
                 END-STRING
             ELSE
                 MOVE CLIENTES-CNPJ(1:18) TO WRK-REL-CNPJ-FORMAT
             END-IF
             MOVE 0 TO WRK-REL-DIGITOS-QT
             PERFORM VARYING WRK-REL-INDICE FROM 1 BY 1
               UNTIL WRK-REL-INDICE > 15
                 IF CLIENTES-FONE-FIXO(WRK-REL-INDICE:1)
                   IS NUMERIC
                     ADD 1 TO WRK-REL-DIGITOS-QT
                     MOVE CLIENTES-FONE-FIXO(WRK-REL-INDICE:1)
                       TO WRK-REL-DIGITOS(WRK-REL-DIGITOS-QT:1)
                 END-IF
             END-PERFORM
             EVALUATE WRK-REL-DIGITOS-QT
               WHEN 10
                 STRING '(' WRK-REL-DIGITOS(1:2) ')'
                        WRK-REL-DIGITOS(3:4) '-'
                        WRK-REL-DIGITOS(7:4)
                   INTO WRK-REL-FIXO-FORMAT
                 END-STRING
               WHEN 8
                 STRING '(  )' WRK-REL-DIGITOS(1:4) '-'
                        WRK-REL-DIGITOS(5:4)
                   INTO WRK-REL-FIXO-FORMAT
                 END-STRING
               WHEN OTHER
                 MOVE CLIENTES-FONE-FIXO TO WRK-REL-FIXO-FORMAT
             END-EVALUATE
             MOVE SPACES TO WRK-REL-DIGITOS
             MOVE 0 TO WRK-REL-DIGITOS-QT
             PERFORM VARYING WRK-REL-INDICE FROM 1 BY 1
               UNTIL WRK-REL-INDICE > 15
                 IF CLIENTES-CELULAR(WRK-REL-INDICE:1)
                   IS NUMERIC
                     ADD 1 TO WRK-REL-DIGITOS-QT
                     MOVE CLIENTES-CELULAR(WRK-REL-INDICE:1)
                       TO WRK-REL-DIGITOS(WRK-REL-DIGITOS-QT:1)
                 END-IF
             END-PERFORM
             EVALUATE WRK-REL-DIGITOS-QT
               WHEN 13
                 STRING '(' WRK-REL-DIGITOS(1:2) ')'
                        WRK-REL-DIGITOS(3:7) '-'
                        WRK-REL-DIGITOS(10:4)
                   INTO WRK-REL-CELULAR-FORMAT
                 END-STRING
               WHEN 11
                 STRING '(' WRK-REL-DIGITOS(1:2) ')'
                        WRK-REL-DIGITOS(3:5) '-'
                        WRK-REL-DIGITOS(8:4)
                   INTO WRK-REL-CELULAR-FORMAT
                 END-STRING
               WHEN 9
                 STRING '(  )' WRK-REL-DIGITOS(1:5) '-'
                        WRK-REL-DIGITOS(6:4)
                   INTO WRK-REL-CELULAR-FORMAT
                 END-STRING
               WHEN 7
                 STRING '(  )' WRK-REL-DIGITOS(1:5) '-'
                        WRK-REL-DIGITOS(6:2)
                   INTO WRK-REL-CELULAR-FORMAT
                 END-STRING
               WHEN OTHER
                 MOVE CLIENTES-CELULAR TO WRK-REL-CELULAR-FORMAT
             END-EVALUATE.

       9100-RELATORIODISCO.
             MOVE 'MODULO - RELATORIO ' TO WRK-MODULO.
             PERFORM 1090-EXIBIR-TELA.
             MOVE 0 TO WRK-QTREGISTROS.
             CALL "mysql_list_start" RETURNING WRK-DB-STATUS
             IF WRK-DB-STATUS = 0
                 OPEN OUTPUT RELATO
                 MOVE 'RELATORIO DE CLIENTES' TO RELATO-REG
                 WRITE RELATO-REG
                 MOVE SPACES TO RELATO-REG
                 MOVE 'CPF' TO RELATO-CPF
                 MOVE 'CNPJ' TO RELATO-CNPJ
                 MOVE 'NOME' TO RELATO-NOME
                 WRITE RELATO-REG
                 MOVE SPACES TO RELATO-REG
                 MOVE 'E-MAIL' TO RELATO-EMAIL
                 MOVE 'TEL. FIXO' TO RELATO-FIXO
                 MOVE 'TEL. CELULAR' TO RELATO-CELULAR
                 WRITE RELATO-REG
                 PERFORM UNTIL WRK-DB-STATUS NOT = 0
                     CALL "mysql_list_next"
                       USING BY REFERENCE CLIENTES-CPF
                                        CLIENTES-CNPJ
                                        CLIENTES-TELEFONE-LEGADO
                                        CLIENTES-FONE-FIXO
                                        CLIENTES-CELULAR
                                        CLIENTES-NOME
                                        CLIENTES-EMAIL
                                        CLIENTES-RES-RUA
                                        CLIENTES-RES-BAIRRO
                                        CLIENTES-RES-CIDADE
                                        CLIENTES-RES-ESTADO
                                        CLIENTES-COM-RUA
                                        CLIENTES-COM-BAIRRO
                                        CLIENTES-COM-CIDADE
                                        CLIENTES-COM-ESTADO
                       RETURNING WRK-DB-STATUS
                     IF WRK-DB-STATUS = 0
                         ADD 1 TO WRK-QTREGISTROS
                         PERFORM 9150-FORMATAR-RELATORIO
                         MOVE SPACES TO RELATO-REG
                         MOVE WRK-REL-CPF-FORMAT TO RELATO-CPF
                         MOVE WRK-REL-CNPJ-FORMAT TO RELATO-CNPJ
                         MOVE CLIENTES-NOME TO RELATO-NOME
                         WRITE RELATO-REG
                         MOVE SPACES TO RELATO-REG
                         MOVE CLIENTES-EMAIL TO RELATO-EMAIL
                         MOVE WRK-REL-FIXO-FORMAT TO RELATO-FIXO
                         MOVE WRK-REL-CELULAR-FORMAT TO
                           RELATO-CELULAR
                         WRITE RELATO-REG
                     END-IF
                 END-PERFORM
                 CLOSE RELATO
                 CALL "mysql_list_close"
             END-IF
             IF WRK-DB-STATUS = -1
                 PERFORM 9300-ERRO-MYSQL
             ELSE
                 MOVE 'REGISTROS LIDOS ' TO WRK-MSGERRO
                 MOVE WRK-QTREGISTROS TO WRK-MSGERRO(17:05)
                 ACCEPT MOSTRA-ERRO
             END-IF.

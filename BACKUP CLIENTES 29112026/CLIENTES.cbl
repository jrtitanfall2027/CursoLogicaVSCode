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
       01 RELATO-REG PIC X(135).
       01 RELATO-COLUNAS REDEFINES RELATO-REG.
          05 RELATO-CPF PIC X(11).
          05 FILLER PIC X(2).
          05 RELATO-CNPJ PIC X(14).
          05 FILLER PIC X(2).
          05 RELATO-NOME PIC X(30).
          05 FILLER PIC X(2).
          05 RELATO-EMAIL PIC X(40).
          05 FILLER PIC X(2).
          05 RELATO-FIXO PIC X(15).
          05 FILLER PIC X(2).
          05 RELATO-CELULAR PIC X(15).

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
               10 WRK-REL-CPF   PIC X(11).
               10 WRK-REL-CNPJ  PIC X(14).
               10 WRK-REL-NOME  PIC X(30).
               10 WRK-REL-EMAIL PIC X(30).
               10 WRK-REL-FIXO  PIC X(15).
               10 WRK-REL-CELULAR PIC X(15).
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
            05 LINE 06 COLUMN 13 VALUE 'CNPJ'.
            05 LINE 06 COLUMN 28 VALUE 'NOME'.
            05 LINE 06 COLUMN 59 VALUE 'E-MAIL'.
            05 LINE 06 COLUMN 90 VALUE 'TEL. FIXO'.
            05 LINE 06 COLUMN 106 VALUE 'TEL. CELULAR'.
            05 LINE 08 COLUMN 01 PIC X(11)
               FROM WRK-REL-CPF(1).
            05 LINE 08 COLUMN 13 PIC X(14)
               FROM WRK-REL-CNPJ(1).
            05 LINE 08 COLUMN 28 PIC X(30)
               FROM WRK-REL-NOME(1).
            05 LINE 08 COLUMN 59 PIC X(30)
               FROM WRK-REL-EMAIL(1).
            05 LINE 08 COLUMN 90 PIC X(15)
               FROM WRK-REL-FIXO(1).
            05 LINE 08 COLUMN 106 PIC X(15)
               FROM WRK-REL-CELULAR(1).
            05 LINE 09 COLUMN 01 PIC X(11)
               FROM WRK-REL-CPF(2).
            05 LINE 09 COLUMN 13 PIC X(14)
               FROM WRK-REL-CNPJ(2).
            05 LINE 09 COLUMN 28 PIC X(30)
               FROM WRK-REL-NOME(2).
            05 LINE 09 COLUMN 59 PIC X(30)
               FROM WRK-REL-EMAIL(2).
            05 LINE 09 COLUMN 90 PIC X(15)
               FROM WRK-REL-FIXO(2).
            05 LINE 09 COLUMN 106 PIC X(15)
               FROM WRK-REL-CELULAR(2).
            05 LINE 10 COLUMN 01 PIC X(11)
               FROM WRK-REL-CPF(3).
            05 LINE 10 COLUMN 13 PIC X(14)
               FROM WRK-REL-CNPJ(3).
            05 LINE 10 COLUMN 28 PIC X(30)
               FROM WRK-REL-NOME(3).
            05 LINE 10 COLUMN 59 PIC X(30)
               FROM WRK-REL-EMAIL(3).
            05 LINE 10 COLUMN 90 PIC X(15)
               FROM WRK-REL-FIXO(3).
            05 LINE 10 COLUMN 106 PIC X(15)
               FROM WRK-REL-CELULAR(3).
            05 LINE 11 COLUMN 01 PIC X(11)
               FROM WRK-REL-CPF(4).
            05 LINE 11 COLUMN 13 PIC X(14)
               FROM WRK-REL-CNPJ(4).
            05 LINE 11 COLUMN 28 PIC X(30)
               FROM WRK-REL-NOME(4).
            05 LINE 11 COLUMN 59 PIC X(30)
               FROM WRK-REL-EMAIL(4).
            05 LINE 11 COLUMN 90 PIC X(15)
               FROM WRK-REL-FIXO(4).
            05 LINE 11 COLUMN 106 PIC X(15)
               FROM WRK-REL-CELULAR(4).
            05 LINE 12 COLUMN 01 PIC X(11)
               FROM WRK-REL-CPF(5).
            05 LINE 12 COLUMN 13 PIC X(14)
               FROM WRK-REL-CNPJ(5).
            05 LINE 12 COLUMN 28 PIC X(30)
               FROM WRK-REL-NOME(5).
            05 LINE 12 COLUMN 59 PIC X(30)
               FROM WRK-REL-EMAIL(5).
            05 LINE 12 COLUMN 90 PIC X(15)
               FROM WRK-REL-FIXO(5).
            05 LINE 12 COLUMN 106 PIC X(15)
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
               10 COLUMN PLUS 1 PIC X(10)
                  USING CLIENTES-DATA-NASCIMENTO.
               10 LINE 06 COLUMN 60 VALUE 'NOME FANTASIA:'.
               10 COLUMN PLUS 1 PIC X(40)
                  USING CLIENTES-NOME-FANTASIA.
               10 LINE 07 COLUMN 10 VALUE 'NOME EMPRESARIAL:'.
               10 COLUMN PLUS 1 PIC X(50)
                  USING CLIENTES-RAZAO-SOCIAL.
               10 LINE 07 COLUMN 80 VALUE 'ABERTURA (DD/MM/YYYY):'.
               10 COLUMN PLUS 1 PIC X(10)
                  USING CLIENTES-DATA-ABERTURA.
               10 LINE 08 COLUMN 10
                  VALUE 'TELEFONE FIXO (OPCIONAL):'.
               10 COLUMN PLUS 1 PIC X(15)
                  USING CLIENTES-FONE-FIXO.
               10 LINE 08 COLUMN 60 VALUE 'CELULAR (OPCIONAL):'.
               10 COLUMN PLUS 1 PIC X(15) USING CLIENTES-CELULAR.
               10 LINE 09 COLUMN 10 VALUE 'NOME..........:'.
               10 COLUMN PLUS 1 PIC X(100) USING CLIENTES-NOME.
               10 LINE 10 COLUMN 10 VALUE 'EMAIL.........:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-EMAIL.
               10 LINE 10 COLUMN 70 VALUE 'TELEFONE ANTIGO:'.
               10 COLUMN PLUS 1 PIC X(20)
                  FROM CLIENTES-TELEFONE-LEGADO.
               10 LINE 11 COLUMN 10 VALUE 'ENDERECO RESIDENCIAL'.
               10 LINE 11 COLUMN 70 VALUE 'ENDERECO COMERCIAL'.
               10 LINE 12 COLUMN 10 VALUE 'RES. RUA......:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-RES-RUA.
               10 LINE 12 COLUMN 70 VALUE 'COM. RUA......:'.
               10 COLUMN PLUS 1 PIC X(40) USING CLIENTES-COM-RUA.
               10 LINE 13 COLUMN 10 VALUE 'RES. BAIRRO...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-RES-BAIRRO.
               10 LINE 13 COLUMN 70 VALUE 'COM. BAIRRO...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-COM-BAIRRO.
               10 LINE 14 COLUMN 10 VALUE 'RES. CIDADE...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-RES-CIDADE.
               10 LINE 14 COLUMN 70 VALUE 'COM. CIDADE...:'.
               10 COLUMN PLUS 1 PIC X(30)
                  USING CLIENTES-COM-CIDADE.
               10 LINE 15 COLUMN 10 VALUE 'RES. ESTADO...:'.
               10 COLUMN PLUS 1 PIC X(02)
                  USING CLIENTES-RES-ESTADO.
               10 LINE 15 COLUMN 70 VALUE 'COM. ESTADO...:'.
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
             ACCEPT TELA-REGISTRO.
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
                 ACCEPT TELA-REGISTRO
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
                         MOVE CLIENTES-CPF(1:11) TO
                           WRK-REL-CPF(WRK-CONTALINHA)
                         MOVE CLIENTES-CNPJ(1:14) TO
                           WRK-REL-CNPJ(WRK-CONTALINHA)
                         MOVE CLIENTES-NOME TO
                           WRK-REL-NOME(WRK-CONTALINHA)
                         MOVE CLIENTES-EMAIL TO
                           WRK-REL-EMAIL(WRK-CONTALINHA)
                         MOVE CLIENTES-FONE-FIXO TO
                           WRK-REL-FIXO(WRK-CONTALINHA)
                         MOVE CLIENTES-CELULAR TO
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
                         MOVE SPACES TO RELATO-REG
                         MOVE CLIENTES-CPF(1:11) TO RELATO-CPF
                         MOVE CLIENTES-CNPJ(1:14) TO RELATO-CNPJ
                         MOVE CLIENTES-NOME TO RELATO-NOME
                         MOVE CLIENTES-EMAIL TO RELATO-EMAIL
                         MOVE CLIENTES-FONE-FIXO TO RELATO-FIXO
                         MOVE CLIENTES-CELULAR TO RELATO-CELULAR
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

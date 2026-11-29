#include <stdio.h>
#include <string.h>
#include <stdlib.h>

typedef void * SQLHANDLE;
typedef short SQLRETURN;
typedef short SQLSMALLINT;
typedef unsigned short SQLUSMALLINT;
typedef int SQLINTEGER;
typedef unsigned long SQLULEN;
typedef long SQLLEN;
typedef unsigned char SQLCHAR;
typedef void * SQLPOINTER;
typedef void * HMODULE;

#define SQL_SUCCESS 0
#define SQL_SUCCESS_WITH_INFO 1
#define SQL_NO_DATA 100
#define SQL_HANDLE_ENV 1
#define SQL_HANDLE_DBC 2
#define SQL_HANDLE_STMT 3
#define SQL_ATTR_ODBC_VERSION 200
#define SQL_OV_ODBC3 3
#define SQL_DRIVER_NOPROMPT 0
#define SQL_C_CHAR 1
#define SQL_VARCHAR 12
#define SQL_PARAM_INPUT 1
#define SQL_NTS -3

__declspec(dllimport) HMODULE __stdcall LoadLibraryA(const char *);
__declspec(dllimport) void * __stdcall GetProcAddress(HMODULE, const char *);
__declspec(dllimport) int __stdcall FreeLibrary(HMODULE);

typedef SQLRETURN (__stdcall *ALLOC_HANDLE)(
    SQLSMALLINT, SQLHANDLE, SQLHANDLE *);
typedef SQLRETURN (__stdcall *SET_ENV_ATTR)(
    SQLHANDLE, SQLINTEGER, SQLPOINTER, SQLINTEGER);
typedef SQLRETURN (__stdcall *DRIVER_CONNECT)(
    SQLHANDLE, void *, SQLCHAR *, SQLSMALLINT, SQLCHAR *,
    SQLSMALLINT, SQLSMALLINT *, SQLUSMALLINT);
typedef SQLRETURN (__stdcall *DISCONNECT)(SQLHANDLE);
typedef SQLRETURN (__stdcall *FREE_HANDLE)(SQLSMALLINT, SQLHANDLE);
typedef SQLRETURN (__stdcall *EXEC_DIRECT)(
    SQLHANDLE, SQLCHAR *, SQLINTEGER);
typedef SQLRETURN (__stdcall *PREPARE)(
    SQLHANDLE, SQLCHAR *, SQLINTEGER);
typedef SQLRETURN (__stdcall *BIND_PARAMETER)(
    SQLHANDLE, SQLUSMALLINT, SQLSMALLINT, SQLSMALLINT,
    SQLSMALLINT, SQLULEN, SQLSMALLINT, SQLPOINTER,
    SQLLEN, SQLLEN *);
typedef SQLRETURN (__stdcall *EXECUTE)(SQLHANDLE);
typedef SQLRETURN (__stdcall *FETCH)(SQLHANDLE);
typedef SQLRETURN (__stdcall *GET_DATA)(
    SQLHANDLE, SQLUSMALLINT, SQLSMALLINT, SQLPOINTER,
    SQLLEN, SQLLEN *);
typedef SQLRETURN (__stdcall *ROW_COUNT)(SQLHANDLE, SQLLEN *);
typedef SQLRETURN (__stdcall *GET_DIAG_REC)(
    SQLSMALLINT, SQLHANDLE, SQLSMALLINT, SQLCHAR *,
    SQLINTEGER *, SQLCHAR *, SQLSMALLINT, SQLSMALLINT *);

static HMODULE odbc_module;
static SQLHANDLE env_handle;
static SQLHANDLE dbc_handle;
static SQLHANDLE list_handle;
static ALLOC_HANDLE api_alloc_handle;
static SET_ENV_ATTR api_set_env_attr;
static DRIVER_CONNECT api_driver_connect;
static DISCONNECT api_disconnect;
static FREE_HANDLE api_free_handle;
static EXEC_DIRECT api_exec_direct;
static PREPARE api_prepare;
static BIND_PARAMETER api_bind_parameter;
static EXECUTE api_execute;
static FETCH api_fetch;
static GET_DATA api_get_data;
static ROW_COUNT api_row_count;
static GET_DIAG_REC api_get_diag_rec;
static char last_error[256];
static char last_state[6];

static int success(SQLRETURN rc)
{
    return rc == SQL_SUCCESS || rc == SQL_SUCCESS_WITH_INFO;
}

static void set_error(const char *text)
{
    strncpy(last_error, text, sizeof(last_error) - 1);
    last_error[sizeof(last_error) - 1] = '\0';
    last_state[0] = '\0';
}

static void get_error(SQLSMALLINT handle_type, SQLHANDLE handle)
{
    SQLINTEGER native_error = 0;
    SQLSMALLINT message_length = 0;

    set_error("ODBC operation failed");
    if (api_get_diag_rec == NULL || handle == NULL)
        return;

    api_get_diag_rec(handle_type, handle, 1,
        (SQLCHAR *)last_state, &native_error,
        (SQLCHAR *)last_error, (SQLSMALLINT)sizeof(last_error),
        &message_length);
    last_error[sizeof(last_error) - 1] = '\0';
}

static void *load_symbol(const char *name)
{
    return GetProcAddress(odbc_module, name);
}

static int load_odbc(void)
{
    if (odbc_module != NULL)
        return 0;

    odbc_module = LoadLibraryA("odbc32.dll");
    if (odbc_module == NULL) {
        set_error("Windows ODBC driver manager is unavailable");
        return -1;
    }

#define LOAD_API(field, symbol) \
    field = (void *)load_symbol(symbol); \
    if (field == NULL) { \
        set_error("Windows ODBC API is incomplete"); \
        return -1; \
    }
    LOAD_API(api_alloc_handle, "SQLAllocHandle")
    LOAD_API(api_set_env_attr, "SQLSetEnvAttr")
    LOAD_API(api_driver_connect, "SQLDriverConnectA")
    LOAD_API(api_disconnect, "SQLDisconnect")
    LOAD_API(api_free_handle, "SQLFreeHandle")
    LOAD_API(api_exec_direct, "SQLExecDirectA")
    LOAD_API(api_prepare, "SQLPrepareA")
    LOAD_API(api_bind_parameter, "SQLBindParameter")
    LOAD_API(api_execute, "SQLExecute")
    LOAD_API(api_fetch, "SQLFetch")
    LOAD_API(api_get_data, "SQLGetData")
    LOAD_API(api_row_count, "SQLRowCount")
    LOAD_API(api_get_diag_rec, "SQLGetDiagRecA")
#undef LOAD_API
    return 0;
}

static void field_to_string(char *out, size_t out_size,
                            const char *in, size_t in_size)
{
    size_t length = in_size;

    while (length > 0 && (in[length - 1] == ' ' || in[length - 1] == '\0'))
        --length;
    if (length >= out_size)
        length = out_size - 1;
    memcpy(out, in, length);
    out[length] = '\0';
}

static void string_to_field(char *out, size_t out_size, const char *in)
{
    size_t length = strlen(in);

    memset(out, ' ', out_size);
    if (length > out_size)
        length = out_size;
    memcpy(out, in, length);
}

static int normalize_document(char *out, size_t out_size,
                              const char *in, size_t in_size,
                              int allow_empty)
{
    size_t i;
    size_t length = 0;

    for (i = 0; i < in_size && in[i] != '\0'; ++i) {
        unsigned char ch = (unsigned char)in[i];
        if (ch == ' ' || ch == '.' || ch == '-' || ch == '/')
            continue;
        if (ch < '0' || ch > '9' || length + 1 >= out_size) {
            set_error("Use telefone com 9, CPF com 11 ou CNPJ com 14 digitos");
            return -1;
        }
        out[length++] = (char)ch;
    }
    out[length] = '\0';
    if (allow_empty && length == 0)
        return 0;
    if (length != 9 && length != 11 && length != 14) {
        set_error("Use telefone com 9, CPF com 11 ou CNPJ com 14 digitos");
        return -1;
    }
    return (int)length;
}

static int bind_document(SQLHANDLE stmt, SQLUSMALLINT position,
                         char *document, SQLLEN *length)
{
    *length = (SQLLEN)strlen(document);
    return success(api_bind_parameter(
        stmt, position, SQL_PARAM_INPUT, SQL_C_CHAR, SQL_VARCHAR,
        (SQLULEN)*length, 0, document, 15, length));
}

static void clear_secret(char *secret)
{
    volatile char *p = secret;
    while (*p != '\0')
        *p++ = '\0';
}

static SQLRETURN execute_direct(const char *sql)
{
    SQLHANDLE stmt = NULL;
    SQLRETURN rc = api_alloc_handle(SQL_HANDLE_STMT, dbc_handle, &stmt);

    if (!success(rc)) {
        get_error(SQL_HANDLE_DBC, dbc_handle);
        return rc;
    }
    rc = api_exec_direct(stmt, (SQLCHAR *)sql, SQL_NTS);
    if (!success(rc))
        get_error(SQL_HANDLE_STMT, stmt);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    return rc;
}

static SQLHANDLE prepare_statement(const char *sql)
{
    SQLHANDLE stmt = NULL;
    SQLRETURN rc = api_alloc_handle(SQL_HANDLE_STMT, dbc_handle, &stmt);

    if (!success(rc)) {
        get_error(SQL_HANDLE_DBC, dbc_handle);
        return NULL;
    }
    rc = api_prepare(stmt, (SQLCHAR *)sql, SQL_NTS);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return NULL;
    }
    return stmt;
}

static int bind_text(SQLHANDLE stmt, SQLUSMALLINT position,
                     char *value, SQLLEN capacity, SQLULEN column_size,
                     SQLLEN *length)
{
    *length = (SQLLEN)strlen(value);

    return success(api_bind_parameter(
        stmt, position, SQL_PARAM_INPUT, SQL_C_CHAR, SQL_VARCHAR,
        column_size, 0, value, capacity, length));
}

static int valid_cpf(const char *cpf)
{
    int sum = 0;
    int remainder;
    int digit;
    size_t i;

    if (strlen(cpf) != 11)
        return 0;
    for (i = 1; i < 11; ++i) {
        if (cpf[i] != cpf[0])
            break;
    }
    if (i == 11)
        return 0;
    for (i = 0; i < 9; ++i)
        sum += (cpf[i] - '0') * (10 - (int)i);
    remainder = sum % 11;
    digit = remainder < 2 ? 0 : 11 - remainder;
    if (cpf[9] - '0' != digit)
        return 0;
    sum = 0;
    for (i = 0; i < 10; ++i)
        sum += (cpf[i] - '0') * (11 - (int)i);
    remainder = sum % 11;
    digit = remainder < 2 ? 0 : 11 - remainder;
    return cpf[10] - '0' == digit;
}

static int valid_cnpj(const char *cnpj)
{
    static const int first_weights[] = {
        5, 4, 3, 2, 9, 8, 7, 6, 5, 4, 3, 2
    };
    static const int second_weights[] = {
        6, 5, 4, 3, 2, 9, 8, 7, 6, 5, 4, 3, 2
    };
    int sum = 0;
    int remainder;
    int digit;
    size_t i;

    if (strlen(cnpj) != 14)
        return 0;
    for (i = 1; i < 14; ++i) {
        if (cnpj[i] != cnpj[0])
            break;
    }
    if (i == 14)
        return 0;
    for (i = 0; i < 12; ++i)
        sum += (cnpj[i] - '0') * first_weights[i];
    remainder = sum % 11;
    digit = remainder < 2 ? 0 : 11 - remainder;
    if (cnpj[12] - '0' != digit)
        return 0;
    sum = 0;
    for (i = 0; i < 13; ++i)
        sum += (cnpj[i] - '0') * second_weights[i];
    remainder = sum % 11;
    digit = remainder < 2 ? 0 : 11 - remainder;
    return cnpj[13] - '0' == digit;
}

static int document_exists(const char *cpf_value, const char *cnpj_value)
{
    SQLHANDLE stmt = prepare_statement(
        "SELECT 1 FROM clientes_documentos WHERE cpf = ? OR cnpj = ? "
        "UNION ALL SELECT 1 FROM PESSOA_FISICA WHERE CPF = ? "
        "UNION ALL SELECT 1 FROM MEI WHERE CNPJ = ?");
    SQLLEN lengths[4];
    SQLRETURN rc;
    char cpf[15], cnpj[15];

    if (stmt == NULL)
        return -1;
    snprintf(cpf, sizeof(cpf), "%s", cpf_value);
    snprintf(cnpj, sizeof(cnpj), "%s", cnpj_value);
    if (!bind_text(stmt, 1, cpf, sizeof(cpf), 11, &lengths[0]) ||
        !bind_text(stmt, 2, cnpj, sizeof(cnpj), 14, &lengths[1]) ||
        !bind_text(stmt, 3, cpf, sizeof(cpf), 11, &lengths[2]) ||
        !bind_text(stmt, 4, cnpj, sizeof(cnpj), 14, &lengths[3])) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_fetch(stmt);
    if (rc != SQL_NO_DATA && !success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    api_free_handle(SQL_HANDLE_STMT, stmt);
    return rc == SQL_NO_DATA ? 0 : 1;
}

static int delete_by_value(const char *sql, const char *value, size_t size)
{
    SQLHANDLE stmt = prepare_statement(sql);
    SQLLEN length;
    SQLRETURN rc;
    char text[151];

    if (stmt == NULL)
        return -1;
    field_to_string(text, sizeof(text), value, size);
    if (!bind_text(stmt, 1, text, sizeof(text), (SQLULEN)strlen(text),
                   &length)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc))
        get_error(SQL_HANDLE_STMT, stmt);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    return success(rc) ? 0 : -1;
}

static int insert_person(const char *cpf_value, const char *name_value,
                         const char *birth_value)
{
    SQLHANDLE stmt = prepare_statement(
        "INSERT INTO PESSOA_FISICA (CPF, NOME, DATA_NASCIMENTO) "
        "VALUES (?, ?, NULLIF(?, ''))");
    SQLLEN lengths[3];
    char cpf[15], name[101], birth[11];
    SQLRETURN rc;

    if (stmt == NULL)
        return -1;
    snprintf(cpf, sizeof(cpf), "%s", cpf_value);
    field_to_string(name, sizeof(name), name_value, 100);
    field_to_string(birth, sizeof(birth), birth_value, 10);
    if (!bind_text(stmt, 1, cpf, sizeof(cpf), 11, &lengths[0]) ||
        !bind_text(stmt, 2, name, sizeof(name), 100, &lengths[1]) ||
        !bind_text(stmt, 3, birth, sizeof(birth), 10, &lengths[2])) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc))
        get_error(SQL_HANDLE_STMT, stmt);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    if (success(rc))
        return 0;
    return strcmp(last_state, "23000") == 0 ? 1 : -1;
}

static int insert_mei(const char *cnpj_value, const char *cpf_value,
                      const char *fantasy_value, const char *business_value,
                      const char *opened_value)
{
    SQLHANDLE stmt = prepare_statement(
        "INSERT INTO MEI (CNPJ, CPF_TITULAR, NOME_FANTASIA, "
        "RAZAO_SOCIAL, DATA_ABERTURA) VALUES (?, ?, NULLIF(?, ''), "
        "NULLIF(?, ''), NULLIF(?, ''))");
    SQLLEN lengths[5];
    char cnpj[19], cpf[15], fantasy[101], business[151], opened[11];
    SQLRETURN rc;

    if (stmt == NULL)
        return -1;
    snprintf(cnpj, sizeof(cnpj), "%s", cnpj_value);
    snprintf(cpf, sizeof(cpf), "%s", cpf_value);
    field_to_string(fantasy, sizeof(fantasy), fantasy_value, 100);
    field_to_string(business, sizeof(business), business_value, 150);
    field_to_string(opened, sizeof(opened), opened_value, 10);
    if (!bind_text(stmt, 1, cnpj, sizeof(cnpj), 14, &lengths[0]) ||
        !bind_text(stmt, 2, cpf, sizeof(cpf), 11, &lengths[1]) ||
        !bind_text(stmt, 3, fantasy, sizeof(fantasy), 100, &lengths[2]) ||
        !bind_text(stmt, 4, business, sizeof(business), 150, &lengths[3]) ||
        !bind_text(stmt, 5, opened, sizeof(opened), 10, &lengths[4])) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc))
        get_error(SQL_HANDLE_STMT, stmt);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    if (success(rc))
        return 0;
    return strcmp(last_state, "23000") == 0 ? 1 : -1;
}

static int column_exists(const char *table, const char *column)
{
    SQLHANDLE stmt;
    SQLRETURN rc;
    SQLLEN table_length;
    SQLLEN column_length;
    SQLLEN value_length = 0;
    char count_text[16];
    size_t table_name_length = strlen(table);
    size_t name_length = strlen(column);

    stmt = prepare_statement(
        "SELECT COUNT(*) FROM information_schema.columns "
        "WHERE table_schema = DATABASE() "
        "AND table_name = ? AND column_name = ?");
    if (stmt == NULL)
        return -1;
    table_length = (SQLLEN)table_name_length;
    column_length = (SQLLEN)name_length;
    if (!success(api_bind_parameter(stmt, 1, SQL_PARAM_INPUT, SQL_C_CHAR,
            SQL_VARCHAR, (SQLULEN)table_name_length, 0,
            (SQLPOINTER)table, (SQLLEN)table_name_length + 1,
            &table_length)) ||
        !success(api_bind_parameter(stmt, 2, SQL_PARAM_INPUT, SQL_C_CHAR,
            SQL_VARCHAR, (SQLULEN)name_length, 0, (SQLPOINTER)column,
            (SQLLEN)name_length + 1, &column_length))) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_fetch(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    memset(count_text, 0, sizeof(count_text));
    if (!success(api_get_data(stmt, 1, SQL_C_CHAR, count_text,
                              sizeof(count_text), &value_length))) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    api_free_handle(SQL_HANDLE_STMT, stmt);
    return atoi(count_text) > 0;
}

static int ensure_column(const char *column, const char *definition)
{
    char sql[192];
    int sql_length;
    int exists = column_exists("clientes_documentos", column);

    if (exists < 0)
        return -1;
    if (exists)
        return 0;

    sql_length = snprintf(sql, sizeof(sql),
                          "ALTER TABLE clientes_documentos "
                          "ADD COLUMN `%s` %s", column, definition);
    if (sql_length < 0 || (size_t)sql_length >= sizeof(sql)) {
        set_error("Database column definition is too long");
        return -1;
    }
    return success(execute_direct(sql)) ? 0 : -1;
}

static int ensure_document_id(void)
{
    int exists = column_exists("clientes_documentos", "id");

    if (exists < 0)
        return -1;
    if (exists)
        return 0;
    return success(execute_direct(
        "ALTER TABLE clientes_documentos "
        "DROP PRIMARY KEY, "
        "MODIFY COLUMN cpf CHAR(11) NULL, "
        "ADD COLUMN id BIGINT UNSIGNED NOT NULL AUTO_INCREMENT "
        "PRIMARY KEY FIRST, "
        "ADD UNIQUE KEY uq_clientes_documentos_cpf (cpf)")) ? 0 : -1;
}

static int get_text_column(SQLHANDLE stmt, SQLUSMALLINT column,
                           char *out, size_t out_size,
                           SQLLEN *value_length)
{
    memset(out, 0, out_size);
    return success(api_get_data(stmt, column, SQL_C_CHAR, out,
                                 (SQLLEN)out_size, value_length));
}

static int append_password(char *out, size_t capacity, size_t *used,
                           const char *password)
{
    size_t i;
    int count = snprintf(out + *used, capacity - *used, "PASSWORD={");
    if (count < 0 || (size_t)count >= capacity - *used)
        return -1;
    *used += (size_t)count;
    for (i = 0; password[i] != '\0'; ++i) {
        if (*used + 3 >= capacity)
            return -1;
        if (password[i] == '}')
            out[(*used)++] = '}';
        out[(*used)++] = password[i];
    }
    if (*used + 3 >= capacity)
        return -1;
    out[(*used)++] = '}';
    out[(*used)++] = ';';
    out[*used] = '\0';
    return 0;
}

int mysql_connect(char *host_field, char *port_field,
                  char *database_field, char *user_field,
                  char *password_field)
{
    char host[33], port[6], database[33], user[33], password[128];
    char connect_string[512];
    char sql[256];
    size_t used = 0;
    int connect_length;
    SQLRETURN rc;

    if (load_odbc() != 0)
        return -1;
    field_to_string(host, sizeof(host), host_field, 32);
    field_to_string(port, sizeof(port), port_field, 5);
    field_to_string(database, sizeof(database), database_field, 32);
    field_to_string(user, sizeof(user), user_field, 32);
    field_to_string(password, sizeof(password), password_field, 128);
    if (host[0] == '\0' || port[0] == '\0' ||
        database[0] == '\0' || user[0] == '\0') {
        set_error("MySQL connection settings are incomplete");
        clear_secret(password);
        return -1;
    }
    if (strspn(database, "abcdefghijklmnopqrstuvwxyz"
                         "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_") !=
        strlen(database)) {
        set_error("Invalid MySQL database name");
        clear_secret(password);
        return -1;
    }

    rc = api_alloc_handle(SQL_HANDLE_ENV, NULL, &env_handle);
    if (!success(rc)) {
        get_error(SQL_HANDLE_ENV, env_handle);
        clear_secret(password);
        return -1;
    }
    rc = api_set_env_attr(env_handle, SQL_ATTR_ODBC_VERSION,
                          (SQLPOINTER)SQL_OV_ODBC3, 0);
    if (!success(rc)) {
        get_error(SQL_HANDLE_ENV, env_handle);
        clear_secret(password);
        return -1;
    }
    rc = api_alloc_handle(SQL_HANDLE_DBC, env_handle, &dbc_handle);
    if (!success(rc)) {
        get_error(SQL_HANDLE_ENV, env_handle);
        clear_secret(password);
        return -1;
    }

    strcpy(connect_string, "DRIVER={MySQL ODBC 8.0 Unicode Driver};");
    used = strlen(connect_string);
    connect_length = snprintf(connect_string + used,
        sizeof(connect_string) - used,
        "SERVER=%s;PORT=%s;USER=%s;", host, port, user);
    if (connect_length < 0 ||
        (size_t)connect_length >= sizeof(connect_string) - used) {
        set_error("MySQL connection settings are too long");
        clear_secret(password);
        clear_secret(connect_string);
        return -1;
    }
    used += (size_t)connect_length;
    if (append_password(connect_string, sizeof(connect_string), &used,
                        password) != 0) {
        set_error("MySQL connection settings are too long");
        clear_secret(password);
        clear_secret(connect_string);
        return -1;
    }
    rc = api_driver_connect(dbc_handle, NULL,
        (SQLCHAR *)connect_string, SQL_NTS, NULL, 0, NULL,
        SQL_DRIVER_NOPROMPT);
    clear_secret(password);
    clear_secret(connect_string);
    if (!success(rc)) {
        get_error(SQL_HANDLE_DBC, dbc_handle);
        return -1;
    }

    snprintf(sql, sizeof(sql),
        "CREATE DATABASE IF NOT EXISTS `%s` CHARACTER SET utf8mb4",
        database);
    if (!success(execute_direct(sql)))
        return -1;
    snprintf(sql, sizeof(sql), "USE `%s`", database);
    if (!success(execute_direct(sql)))
        return -1;
    if (!success(execute_direct(
        "CREATE TABLE IF NOT EXISTS clientes ("
        "telefone CHAR(9) NOT NULL PRIMARY KEY,"
        "nome VARCHAR(100) NOT NULL,"
        "email VARCHAR(40) NOT NULL"
        ") CHARACTER SET utf8mb4"))) {
        return -1;
    }
    if (!success(execute_direct(
        "CREATE TABLE IF NOT EXISTS clientes_telefone_migrados ("
        "telefone CHAR(9) NOT NULL PRIMARY KEY"
        ") CHARACTER SET utf8mb4"))) {
        return -1;
    }
    if (!success(execute_direct(
        "CREATE TABLE IF NOT EXISTS clientes_documentos ("
        "id BIGINT UNSIGNED NOT NULL AUTO_INCREMENT PRIMARY KEY,"
        "cpf CHAR(11) NULL UNIQUE,"
        "cnpj CHAR(14) NULL UNIQUE,"
        "telefone_legado VARCHAR(20) NULL UNIQUE,"
        "nome VARCHAR(30) NOT NULL,"
        "email VARCHAR(40) NOT NULL"
        ") CHARACTER SET utf8mb4"))) {
        return -1;
    }
    if (!success(execute_direct(
        "CREATE TABLE IF NOT EXISTS PESSOA_FISICA ("
        "CPF CHAR(11) PRIMARY KEY,"
        "NOME VARCHAR(100),"
        "DATA_NASCIMENTO DATE"
        ") CHARACTER SET utf8mb4"))) {
        return -1;
    }
    if (!success(execute_direct(
        "CREATE TABLE IF NOT EXISTS MEI ("
        "CNPJ CHAR(14) PRIMARY KEY,"
        "CPF_TITULAR CHAR(11),"
        "NOME_FANTASIA VARCHAR(100),"
        "RAZAO_SOCIAL VARCHAR(150),"
        "DATA_ABERTURA DATE,"
        "FOREIGN KEY (CPF_TITULAR) REFERENCES PESSOA_FISICA(CPF)"
        ") CHARACTER SET utf8mb4"))) {
        return -1;
    }
    if (    ensure_document_id() != 0 ||
    !success(execute_direct(
        "ALTER TABLE clientes_documentos "
        "MODIFY COLUMN nome VARCHAR(100) NOT NULL")) ||
        ensure_column("telefone_legado", "VARCHAR(20) NULL UNIQUE") != 0 ||
        ensure_column("telefone_fixo", "VARCHAR(15) NULL") != 0 ||
        ensure_column("celular", "VARCHAR(15) NULL") != 0 ||
        ensure_column("residencial_rua", "VARCHAR(40) NULL") != 0 ||
        ensure_column("residencial_bairro", "VARCHAR(30) NULL") != 0 ||
        ensure_column("residencial_cidade", "VARCHAR(30) NULL") != 0 ||
        ensure_column("residencial_estado", "CHAR(2) NULL") != 0 ||
        ensure_column("comercial_rua", "VARCHAR(40) NULL") != 0 ||
        ensure_column("comercial_bairro", "VARCHAR(30) NULL") != 0 ||
        ensure_column("comercial_cidade", "VARCHAR(30) NULL") != 0 ||
        ensure_column("comercial_estado", "CHAR(2) NULL") != 0) {
        return -1;
    }
    if (!success(execute_direct(
        "INSERT IGNORE INTO clientes_documentos "
        "(telefone_legado, nome, email) "
        "SELECT CAST(c.telefone AS CHAR), c.nome, c.email "
        "FROM clientes c LEFT JOIN clientes_telefone_migrados m "
        "ON m.telefone = c.telefone "
        "WHERE c.telefone IS NOT NULL AND TRIM(c.telefone) <> '' "
        "AND m.telefone IS NULL"))) {
        return -1;
    }
    if (!success(execute_direct(
        "INSERT IGNORE INTO clientes_telefone_migrados (telefone) "
        "SELECT telefone FROM clientes "
        "WHERE telefone IS NOT NULL AND TRIM(telefone) <> ''"))) {
        return -1;
    }
    if (!success(execute_direct(
        "INSERT IGNORE INTO PESSOA_FISICA (CPF, NOME) "
        "SELECT cpf, nome FROM clientes_documentos "
        "WHERE cpf IS NOT NULL AND TRIM(cpf) <> ''"))) {
        return -1;
    }
    if (!success(execute_direct(
        "INSERT IGNORE INTO MEI (CNPJ, CPF_TITULAR) "
        "SELECT cnpj, cpf FROM clientes_documentos "
        "WHERE cnpj IS NOT NULL AND TRIM(cnpj) <> '' "
        "AND cpf IS NOT NULL AND TRIM(cpf) <> ''"))) {
        return -1;
    }
    return 0;
}

int mysql_insert(char *cpf_field, char *cnpj_field,
                 char *birth_field, char *fantasy_field,
                 char *business_field, char *opened_field,
                 char *phone_field, char *mobile_field,
                 char *name_field, char *email_field,
                 char *res_street_field, char *res_neighborhood_field,
                 char *res_city_field, char *res_state_field,
                 char *com_street_field, char *com_neighborhood_field,
                 char *com_city_field, char *com_state_field)
{
    SQLHANDLE stmt = prepare_statement(
        "INSERT INTO clientes_documentos (cpf, cnpj, telefone_fixo, "
        "celular, nome, email, residencial_rua, residencial_bairro, "
        "residencial_cidade, residencial_estado, comercial_rua, "
        "comercial_bairro, comercial_cidade, comercial_estado) "
        "VALUES (?, NULLIF(?, ''), NULLIF(?, ''), NULLIF(?, ''), ?, ?, "
        "NULLIF(?, ''), NULLIF(?, ''), NULLIF(?, ''), NULLIF(?, ''), "
        "NULLIF(?, ''), NULLIF(?, ''), NULLIF(?, ''), NULLIF(?, ''))");
    SQLRETURN rc;
    SQLLEN lengths[14];
    char cpf[15], cnpj[15], phone[16], mobile[16], name[101], email[41];
    char res_street[41], res_neighborhood[31], res_city[31], res_state[3];
    char com_street[41], com_neighborhood[31], com_city[31], com_state[3];
    char birth[11], fantasy[101], business[151], opened[11];
    int cpf_length, cnpj_length, exists, helper_status;

    if (stmt == NULL)
        return -1;
    cpf_length = normalize_document(
        cpf, sizeof(cpf), cpf_field, 14, 0);
    if (cpf_length != 11 || !valid_cpf(cpf)) {
        set_error("CPF invalido");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 2;
    }
    cnpj_length = normalize_document(
        cnpj, sizeof(cnpj), cnpj_field, 18, 1);
    if (cnpj_length < 0 ||
        (cnpj_length != 0 &&
         (cnpj_length != 14 || !valid_cnpj(cnpj)))) {
        set_error("CNPJ invalido");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 3;
    }
    exists = document_exists(cpf, cnpj);
    if (exists != 0) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return exists > 0 ? 1 : -1;
    }
    field_to_string(name, sizeof(name), name_field, 100);
    field_to_string(birth, sizeof(birth), birth_field, 10);
    field_to_string(fantasy, sizeof(fantasy), fantasy_field, 100);
    field_to_string(business, sizeof(business), business_field, 150);
    field_to_string(opened, sizeof(opened), opened_field, 10);
    field_to_string(email, sizeof(email), email_field, 40);
    field_to_string(phone, sizeof(phone), phone_field, 15);
    field_to_string(mobile, sizeof(mobile), mobile_field, 15);
    field_to_string(res_street, sizeof(res_street), res_street_field, 40);
    field_to_string(res_neighborhood, sizeof(res_neighborhood),
                    res_neighborhood_field, 30);
    field_to_string(res_city, sizeof(res_city), res_city_field, 30);
    field_to_string(res_state, sizeof(res_state), res_state_field, 2);
    field_to_string(com_street, sizeof(com_street), com_street_field, 40);
    field_to_string(com_neighborhood, sizeof(com_neighborhood),
                    com_neighborhood_field, 30);
    field_to_string(com_city, sizeof(com_city), com_city_field, 30);
    field_to_string(com_state, sizeof(com_state), com_state_field, 2);
    if (!bind_text(stmt, 1, cpf, sizeof(cpf), 11, &lengths[0]) ||
        !bind_text(stmt, 2, cnpj, sizeof(cnpj), 14, &lengths[1]) ||
        !bind_text(stmt, 3, phone, sizeof(phone), 15, &lengths[2]) ||
        !bind_text(stmt, 4, mobile, sizeof(mobile), 15, &lengths[3]) ||
        !bind_text(stmt, 5, name, sizeof(name), 100, &lengths[4]) ||
        !bind_text(stmt, 6, email, sizeof(email), 40, &lengths[5]) ||
        !bind_text(stmt, 7, res_street, sizeof(res_street), 40,
                   &lengths[6]) ||
        !bind_text(stmt, 8, res_neighborhood, sizeof(res_neighborhood), 30,
                   &lengths[7]) ||
        !bind_text(stmt, 9, res_city, sizeof(res_city), 30, &lengths[8]) ||
        !bind_text(stmt, 10, res_state, sizeof(res_state), 2, &lengths[9]) ||
        !bind_text(stmt, 11, com_street, sizeof(com_street), 40,
                   &lengths[10]) ||
        !bind_text(stmt, 12, com_neighborhood, sizeof(com_neighborhood), 30,
                   &lengths[11]) ||
        !bind_text(stmt, 13, com_city, sizeof(com_city), 30,
                   &lengths[12]) ||
        !bind_text(stmt, 14, com_state, sizeof(com_state), 2, &lengths[13])) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!success(execute_direct("START TRANSACTION"))) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        execute_direct("ROLLBACK");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return strcmp(last_state, "23000") == 0 ? 1 : -1;
    }
    api_free_handle(SQL_HANDLE_STMT, stmt);
    helper_status = insert_person(cpf, name, birth);
    if (helper_status == 0 && cnpj_length != 0)
        helper_status = insert_mei(cnpj, cpf, fantasy, business, opened);
    if (helper_status != 0) {
        execute_direct("ROLLBACK");
        return helper_status == 1 ? 1 : -1;
    }
    if (!success(execute_direct("COMMIT"))) {
        execute_direct("ROLLBACK");
        return -1;
    }
    return 0;
}

int mysql_find(char *document_field,
               char *cpf_field, char *cnpj_field,
               char *birth_field, char *fantasy_field,
               char *business_field, char *opened_field,
               char *legacy_phone_field,
               char *phone_field, char *mobile_field,
               char *name_field, char *email_field,
               char *res_street_field, char *res_neighborhood_field,
               char *res_city_field, char *res_state_field,
               char *com_street_field, char *com_neighborhood_field,
               char *com_city_field, char *com_state_field)
{
    SQLHANDLE stmt = prepare_statement(
        "SELECT d.cpf, d.cnpj, d.telefone_legado, d.telefone_fixo, "
        "d.celular, COALESCE(p.NOME, d.nome), d.email, "
        "d.residencial_rua, d.residencial_bairro, d.residencial_cidade, "
        "d.residencial_estado, d.comercial_rua, d.comercial_bairro, "
        "d.comercial_cidade, d.comercial_estado, "
        "COALESCE(DATE_FORMAT(p.DATA_NASCIMENTO, '%Y-%m-%d'), ''), "
        "COALESCE(m.NOME_FANTASIA, ''), COALESCE(m.RAZAO_SOCIAL, ''), "
        "COALESCE(DATE_FORMAT(m.DATA_ABERTURA, '%Y-%m-%d'), '') "
        "FROM clientes_documentos d "
        "LEFT JOIN PESSOA_FISICA p ON p.CPF = d.cpf "
        "LEFT JOIN MEI m ON m.CPF_TITULAR = p.CPF "
        "WHERE d.cpf = ? OR d.cnpj = ? OR d.telefone_legado = ?");
    SQLRETURN rc;
    SQLLEN document_length, value_length = 0;
    char document[15], cpf[12], cnpj[15], legacy_phone[21];
    char phone[16], mobile[16];
    char name[101], email[41];
    char res_street[41], res_neighborhood[31], res_city[31], res_state[3];
    char com_street[41], com_neighborhood[31], com_city[31], com_state[3];
    char birth[11], fantasy[101], business[151], opened[11];

    if (stmt == NULL)
        return -1;
    if (normalize_document(document, sizeof(document),
                           document_field, 18, 0) < 0) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!bind_document(stmt, 1, document, &document_length) ||
        !bind_document(stmt, 2, document, &document_length) ||
        !bind_document(stmt, 3, document, &document_length)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_fetch(stmt);
    if (rc == SQL_NO_DATA) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 1;
    }
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!get_text_column(stmt, 1, cpf, sizeof(cpf), &value_length) ||
        !get_text_column(stmt, 2, cnpj, sizeof(cnpj), &value_length) ||
        !get_text_column(stmt, 3, legacy_phone, sizeof(legacy_phone),
                         &value_length) ||
        !get_text_column(stmt, 4, phone, sizeof(phone), &value_length) ||
        !get_text_column(stmt, 5, mobile, sizeof(mobile), &value_length) ||
        !get_text_column(stmt, 6, name, sizeof(name), &value_length) ||
        !get_text_column(stmt, 7, email, sizeof(email), &value_length) ||
        !get_text_column(stmt, 8, res_street, sizeof(res_street),
                         &value_length) ||
        !get_text_column(stmt, 9, res_neighborhood, sizeof(res_neighborhood),
                         &value_length) ||
        !get_text_column(stmt, 10, res_city, sizeof(res_city),
                         &value_length) ||
        !get_text_column(stmt, 11, res_state, sizeof(res_state),
                         &value_length) ||
        !get_text_column(stmt, 12, com_street, sizeof(com_street),
                         &value_length) ||
        !get_text_column(stmt, 13, com_neighborhood, sizeof(com_neighborhood),
                         &value_length) ||
        !get_text_column(stmt, 14, com_city, sizeof(com_city),
                         &value_length) ||
        !get_text_column(stmt, 15, com_state, sizeof(com_state),
                         &value_length) ||
        !get_text_column(stmt, 16, birth, sizeof(birth), &value_length) ||
        !get_text_column(stmt, 17, fantasy, sizeof(fantasy), &value_length) ||
        !get_text_column(stmt, 18, business, sizeof(business),
                         &value_length) ||
        !get_text_column(stmt, 19, opened, sizeof(opened), &value_length)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    string_to_field(cpf_field, 14, cpf);
    string_to_field(cnpj_field, 18, cnpj);
    string_to_field(birth_field, 10, birth);
    string_to_field(fantasy_field, 100, fantasy);
    string_to_field(business_field, 150, business);
    string_to_field(opened_field, 10, opened);
    string_to_field(legacy_phone_field, 20, legacy_phone);
    string_to_field(phone_field, 15, phone);
    string_to_field(mobile_field, 15, mobile);
    string_to_field(name_field, 100, name);
    string_to_field(email_field, 40, email);
    string_to_field(res_street_field, 40, res_street);
    string_to_field(res_neighborhood_field, 30, res_neighborhood);
    string_to_field(res_city_field, 30, res_city);
    string_to_field(res_state_field, 2, res_state);
    string_to_field(com_street_field, 40, com_street);
    string_to_field(com_neighborhood_field, 30, com_neighborhood);
    string_to_field(com_city_field, 30, com_city);
    string_to_field(com_state_field, 2, com_state);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    return 0;
}

int mysql_update(char *document_field, char *original_cpf_field,
                 char *cpf_field, char *cnpj_field,
                 char *birth_field, char *fantasy_field,
                 char *business_field, char *opened_field,
                 char *phone_field, char *mobile_field,
                 char *name_field, char *email_field,
                 char *res_street_field, char *res_neighborhood_field,
                 char *res_city_field, char *res_state_field,
                 char *com_street_field, char *com_neighborhood_field,
                 char *com_city_field, char *com_state_field)
{
    SQLHANDLE stmt = prepare_statement(
        "UPDATE clientes_documentos SET "
        "cpf = NULLIF(?, ''), cnpj = NULLIF(?, ''), "
        "telefone_fixo = NULLIF(?, ''), celular = NULLIF(?, ''), "
        "nome = ?, email = ?, "
        "residencial_rua = NULLIF(?, ''), "
        "residencial_bairro = NULLIF(?, ''), "
        "residencial_cidade = NULLIF(?, ''), "
        "residencial_estado = NULLIF(?, ''), "
        "comercial_rua = NULLIF(?, ''), "
        "comercial_bairro = NULLIF(?, ''), "
        "comercial_cidade = NULLIF(?, ''), "
        "comercial_estado = NULLIF(?, '') "
        "WHERE cpf = ? OR cnpj = ? OR telefone_legado = ?");
    SQLRETURN rc;
    char document[15], original_cpf[15], cpf[15], cnpj[15];
    char phone[16], mobile[16], name[101], email[41];
    char res_street[41], res_neighborhood[31], res_city[31], res_state[3];
    char com_street[41], com_neighborhood[31], com_city[31], com_state[3];
    char birth[11], fantasy[101], business[151], opened[11];
    SQLLEN lengths[17];
    int key_length, old_cpf_length, cpf_length, cnpj_length, helper_status;

    if (stmt == NULL)
        return -1;
    key_length = normalize_document(
        document, sizeof(document), document_field, 18, 0);
    if (key_length < 0) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    old_cpf_length = normalize_document(
        original_cpf, sizeof(original_cpf), original_cpf_field, 14, 1);
    if (old_cpf_length < 0 ||
        (old_cpf_length != 0 && old_cpf_length != 11)) {
        set_error("CPF original invalido");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    cpf_length = normalize_document(cpf, sizeof(cpf), cpf_field, 14, 1);
    if (cpf_length < 0 ||
        (cpf_length != 0 &&
         (cpf_length != 11 || !valid_cpf(cpf))) ||
        (cpf_length == 0 && key_length != 9)) {
        set_error("CPF invalido");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 2;
    }
    cnpj_length = normalize_document(cnpj, sizeof(cnpj), cnpj_field, 18, 1);
    if (cnpj_length < 0 ||
        (cnpj_length != 0 &&
         (cnpj_length != 14 || !valid_cnpj(cnpj)))) {
        set_error("CNPJ invalido");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 3;
    }
    if (cpf_length == 0 && cnpj_length != 0) {
        set_error("CPF titular obrigatorio");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return 2;
    }
    if (cpf_length == 0)
        cpf[0] = '\0';
    if (cnpj_length == 0)
        cnpj[0] = '\0';
    field_to_string(phone, sizeof(phone), phone_field, 15);
    field_to_string(mobile, sizeof(mobile), mobile_field, 15);
    field_to_string(name, sizeof(name), name_field, 100);
    field_to_string(birth, sizeof(birth), birth_field, 10);
    field_to_string(fantasy, sizeof(fantasy), fantasy_field, 100);
    field_to_string(business, sizeof(business), business_field, 150);
    field_to_string(opened, sizeof(opened), opened_field, 10);
    field_to_string(email, sizeof(email), email_field, 40);
    field_to_string(res_street, sizeof(res_street), res_street_field, 40);
    field_to_string(res_neighborhood, sizeof(res_neighborhood),
                    res_neighborhood_field, 30);
    field_to_string(res_city, sizeof(res_city), res_city_field, 30);
    field_to_string(res_state, sizeof(res_state), res_state_field, 2);
    field_to_string(com_street, sizeof(com_street), com_street_field, 40);
    field_to_string(com_neighborhood, sizeof(com_neighborhood),
                    com_neighborhood_field, 30);
    field_to_string(com_city, sizeof(com_city), com_city_field, 30);
    field_to_string(com_state, sizeof(com_state), com_state_field, 2);
    if (!bind_text(stmt, 1, cpf, sizeof(cpf), 11, &lengths[0]) ||
        !bind_text(stmt, 2, cnpj, sizeof(cnpj), 14, &lengths[1]) ||
        !bind_text(stmt, 3, phone, sizeof(phone), 15, &lengths[2]) ||
        !bind_text(stmt, 4, mobile, sizeof(mobile), 15, &lengths[3]) ||
        !bind_text(stmt, 5, name, sizeof(name), 100, &lengths[4]) ||
        !bind_text(stmt, 6, email, sizeof(email), 40, &lengths[5]) ||
        !bind_text(stmt, 7, res_street, sizeof(res_street), 40, &lengths[6]) ||
        !bind_text(stmt, 8, res_neighborhood, sizeof(res_neighborhood), 30,
                   &lengths[7]) ||
        !bind_text(stmt, 9, res_city, sizeof(res_city), 30, &lengths[8]) ||
        !bind_text(stmt, 10, res_state, sizeof(res_state), 2, &lengths[9]) ||
        !bind_text(stmt, 11, com_street, sizeof(com_street), 40,
                   &lengths[10]) ||
        !bind_text(stmt, 12, com_neighborhood, sizeof(com_neighborhood), 30,
                   &lengths[11]) ||
        !bind_text(stmt, 13, com_city, sizeof(com_city), 30, &lengths[12]) ||
        !bind_text(stmt, 14, com_state, sizeof(com_state), 2, &lengths[13]) ||
        !bind_document(stmt, 15, document, &lengths[14]) ||
        !bind_document(stmt, 16, document, &lengths[15]) ||
        !bind_document(stmt, 17, document, &lengths[16])) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!success(execute_direct("START TRANSACTION"))) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        execute_direct("ROLLBACK");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return strcmp(last_state, "23000") == 0 ? 1 : -1;
    }
    api_free_handle(SQL_HANDLE_STMT, stmt);
    if (old_cpf_length != 0 &&
        (delete_by_value("DELETE FROM MEI WHERE CPF_TITULAR = ?",
                         original_cpf, sizeof(original_cpf)) != 0 ||
         delete_by_value("DELETE FROM PESSOA_FISICA WHERE CPF = ?",
                         original_cpf, sizeof(original_cpf)) != 0)) {
        execute_direct("ROLLBACK");
        return -1;
    }
    helper_status = 0;
    if (cpf_length != 0)
        helper_status = insert_person(cpf, name, birth);
    if (helper_status == 0 && cnpj_length != 0)
        helper_status = insert_mei(cnpj, cpf, fantasy, business, opened);
    if (helper_status != 0) {
        execute_direct("ROLLBACK");
        return helper_status == 1 ? 1 : -1;
    }
    if (!success(execute_direct("COMMIT"))) {
        execute_direct("ROLLBACK");
        return -1;
    }
    return 0;
}

int mysql_delete(char *document_field, char *cpf_field)
{
    SQLHANDLE stmt = prepare_statement(
        "DELETE FROM clientes_documentos "
        "WHERE cpf = ? OR cnpj = ? OR telefone_legado = ?");
    SQLRETURN rc;
    SQLLEN document_length, cpf_length, rows = 0;
    char document[15], cpf[15];

    if (stmt == NULL)
        return -1;
    if (normalize_document(document, sizeof(document),
                           document_field, 18, 0) < 0) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    cpf_length = normalize_document(cpf, sizeof(cpf), cpf_field, 14, 1);
    if (cpf_length < 0 || (cpf_length != 0 && cpf_length != 11)) {
        set_error("CPF invalido para exclusao");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!bind_document(stmt, 1, document, &document_length) ||
        !bind_document(stmt, 2, document, &document_length) ||
        !bind_document(stmt, 3, document, &document_length)) {
        get_error(SQL_HANDLE_STMT, stmt);
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (!success(execute_direct("START TRANSACTION"))) {
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    if (cpf_length != 0 &&
        (delete_by_value("DELETE FROM MEI WHERE CPF_TITULAR = ?",
                         cpf, sizeof(cpf)) != 0 ||
         delete_by_value("DELETE FROM PESSOA_FISICA WHERE CPF = ?",
                         cpf, sizeof(cpf)) != 0)) {
        execute_direct("ROLLBACK");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    rc = api_execute(stmt);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, stmt);
        execute_direct("ROLLBACK");
        api_free_handle(SQL_HANDLE_STMT, stmt);
        return -1;
    }
    api_row_count(stmt, &rows);
    api_free_handle(SQL_HANDLE_STMT, stmt);
    if (!success(execute_direct(rows == 0 ? "ROLLBACK" : "COMMIT")))
        return -1;
    return rows == 0 ? 1 : 0;
}

int mysql_list_start(void)
{
    SQLRETURN rc;

    if (list_handle != NULL) {
        api_free_handle(SQL_HANDLE_STMT, list_handle);
        list_handle = NULL;
    }
    rc = api_alloc_handle(SQL_HANDLE_STMT, dbc_handle, &list_handle);
    if (!success(rc)) {
        get_error(SQL_HANDLE_DBC, dbc_handle);
        return -1;
    }
    rc = api_exec_direct(list_handle,
        (SQLCHAR *)"SELECT cpf, cnpj, telefone_legado, telefone_fixo, "
                   "celular, nome, email, "
                   "residencial_rua, residencial_bairro, "
                   "residencial_cidade, residencial_estado, "
                   "comercial_rua, comercial_bairro, "
                   "comercial_cidade, comercial_estado "
                   "FROM clientes_documentos ORDER BY cpf", SQL_NTS);
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, list_handle);
        api_free_handle(SQL_HANDLE_STMT, list_handle);
        list_handle = NULL;
        return -1;
    }
    return 0;
}

int mysql_list_next(char *cpf_field, char *cnpj_field,
                    char *legacy_phone_field,
                    char *phone_field, char *mobile_field,
                    char *name_field, char *email_field,
                    char *res_street_field, char *res_neighborhood_field,
                    char *res_city_field, char *res_state_field,
                    char *com_street_field, char *com_neighborhood_field,
                    char *com_city_field, char *com_state_field)
{
    SQLRETURN rc;
    SQLLEN value_length = 0;
    char cpf[12], cnpj[15], legacy_phone[21], phone[16], mobile[16];
    char name[31], email[41];
    char res_street[41], res_neighborhood[31], res_city[31], res_state[3];
    char com_street[41], com_neighborhood[31], com_city[31], com_state[3];

    if (list_handle == NULL) {
        set_error("Client report is not open");
        return -1;
    }
    rc = api_fetch(list_handle);
    if (rc == SQL_NO_DATA)
        return 1;
    if (!success(rc)) {
        get_error(SQL_HANDLE_STMT, list_handle);
        return -1;
    }
    if (!get_text_column(list_handle, 1, cpf, sizeof(cpf), &value_length) ||
        !get_text_column(list_handle, 2, cnpj, sizeof(cnpj), &value_length) ||
        !get_text_column(list_handle, 3, legacy_phone, sizeof(legacy_phone),
                         &value_length) ||
        !get_text_column(list_handle, 4, phone, sizeof(phone), &value_length) ||
        !get_text_column(list_handle, 5, mobile, sizeof(mobile), &value_length) ||
        !get_text_column(list_handle, 6, name, sizeof(name), &value_length) ||
        !get_text_column(list_handle, 7, email, sizeof(email), &value_length) ||
        !get_text_column(list_handle, 8, res_street, sizeof(res_street),
                         &value_length) ||
        !get_text_column(list_handle, 9, res_neighborhood,
                         sizeof(res_neighborhood), &value_length) ||
        !get_text_column(list_handle, 10, res_city, sizeof(res_city),
                         &value_length) ||
        !get_text_column(list_handle, 11, res_state, sizeof(res_state),
                         &value_length) ||
        !get_text_column(list_handle, 12, com_street, sizeof(com_street),
                         &value_length) ||
        !get_text_column(list_handle, 13, com_neighborhood,
                         sizeof(com_neighborhood), &value_length) ||
        !get_text_column(list_handle, 14, com_city, sizeof(com_city),
                         &value_length) ||
        !get_text_column(list_handle, 15, com_state, sizeof(com_state),
                         &value_length)) {
        get_error(SQL_HANDLE_STMT, list_handle);
        return -1;
    }
    string_to_field(cpf_field, 14, cpf);
    string_to_field(cnpj_field, 18, cnpj);
    string_to_field(legacy_phone_field, 20, legacy_phone);
    string_to_field(phone_field, 15, phone);
    string_to_field(mobile_field, 15, mobile);
    string_to_field(name_field, 30, name);
    string_to_field(email_field, 40, email);
    string_to_field(res_street_field, 40, res_street);
    string_to_field(res_neighborhood_field, 30, res_neighborhood);
    string_to_field(res_city_field, 30, res_city);
    string_to_field(res_state_field, 2, res_state);
    string_to_field(com_street_field, 40, com_street);
    string_to_field(com_neighborhood_field, 30, com_neighborhood);
    string_to_field(com_city_field, 30, com_city);
    string_to_field(com_state_field, 2, com_state);
    return 0;
}

void mysql_list_close(void)
{
    if (list_handle != NULL && api_free_handle != NULL) {
        api_free_handle(SQL_HANDLE_STMT, list_handle);
        list_handle = NULL;
    }
}

void mysql_get_error(char *out)
{
    string_to_field(out, 80, last_error);
}

void mysql_disconnect(void)
{
    mysql_list_close();
    if (dbc_handle != NULL) {
        if (api_disconnect != NULL)
            api_disconnect(dbc_handle);
        if (api_free_handle != NULL)
            api_free_handle(SQL_HANDLE_DBC, dbc_handle);
        dbc_handle = NULL;
    }
    if (env_handle != NULL) {
        if (api_free_handle != NULL)
            api_free_handle(SQL_HANDLE_ENV, env_handle);
        env_handle = NULL;
    }
    if (odbc_module != NULL) {
        FreeLibrary(odbc_module);
        odbc_module = NULL;
    }
}

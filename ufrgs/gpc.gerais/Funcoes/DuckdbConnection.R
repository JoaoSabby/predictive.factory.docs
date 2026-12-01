#' @title Conexão Persistente do DuckDB com os Catálogos do Projeto
#'
#' @usage DuckdbConnection(storagePath = Sys.getenv("DUCKDB_STORAGE_PATH"))
#'
#' @description
#' Abre, uma única vez por sessão, a conexão do DuckDB usada pelo projeto e anexa os
#' catálogos de trabalho: `im`, `ora`, `ora_bulk`, `dk` e `arrow`. Nas chamadas seguintes,
#' devolve a conexão já aberta.
#'
#' @details
#' A conexão principal é aberta em memória (`:memory:`), com os diretórios de extensões,
#' de secrets e de spill configurados, e carrega as extensões usadas pelo departamento. Em
#' seguida, anexa os catálogos, cujos nomes são os prefixos oficiais das tabelas nas
#' consultas:
#'
#' | Prefixo | Conexão |
#' |:---|:---|
#' | `im` | Banco local em memória (`ATTACH ':memory:' AS im`) |
#' | `ora` | Oracle Database pela extensão `oracle` (secret `ORACLE_CONNECTION`) |
#' | `ora_bulk` | Oracle Database pela extensão `oraduck`, para cargas em lote (secret `ORADUCK_CONNECTION`) |
#' | `dk` | Banco nativo do DuckDB, como cliente do servidor Quack em `quack:localhost:9494` |
#' | `arrow` | Banco local em memória para os dados em Arrow, trocados com o pacote `arrow` |
#'
#' A conexão com o Quack é exclusiva do banco nativo (`dk`). O servidor já está em execução
#' e o token de acesso é lido da variável de ambiente `QUACK_SERVER_TOKEN`; nenhum token
#' fica escrito no código. As credenciais do Oracle vêm de `parSys`, definido pelo
#' `.Rprofile` corporativo.
#'
#' A conexão é guardada na opção `duckdbConnection` e na variável global de mesmo nome.
#'
#' @param storagePath Caminho da pasta de trabalho do DuckDB, onde ficam os secrets
#'   (padrão: variável de ambiente `DUCKDB_STORAGE_PATH`).
#'
#' @returns Objeto `DBIConnection` do DuckDB, invisível.
#'
#' @seealso \code{\link[duckdb]{duckdb}}, \code{\link[DBI]{dbConnect}}
#'
#' @references
#' DuckDB Foundation. ATTACH and DETACH Statements.
#' \url{https://duckdb.org/docs/sql/statements/attach}
#'
#' DuckDB Foundation. Quack Remote Protocol.
#' \url{https://duckdb.org/docs/current/quack/overview}
#'
#' @examples
#' \dontrun{
#' con <- DuckdbConnection()
#' DBI::dbGetQuery(con, "SELECT database_name FROM duckdb_databases()")
#' }
#'
#' @importFrom DBI dbConnect dbExecute dbGetQuery dbIsValid dbQuoteString
#'
#' @export
DuckdbConnection <- function(storagePath = Sys.getenv("DUCKDB_STORAGE_PATH")){
  
  # Busca conexao ja existente
  duckdbConnection <- GetConfig("duckdbConnection")
  
  # Se possui conexao ativa
  if(!is.null(duckdbConnection) && DBI::dbIsValid(duckdbConnection)){
    return(duckdbConnection)
  }
  
  # Permissoes das pastas
  Sys.umask("0002")
  
  # Pasta de trabalho, com os secrets
  fs::dir_create(path = storagePath, recurse = TRUE)
  
  # Pasta temporaria
  tempDirectory <- file.path(tempdir(), "duckdb")
  fs::dir_create(path = tempDirectory, recurse = TRUE)
  
  # Secretes directory
  secretDirectory <- file.path(storagePath, "secrets")
  fs::dir_create(path = secretDirectory, recurse = TRUE)
  
  # Cria a conexao principal em memoria
  duckdbConnection <- DBI::dbConnect(
    drv = duckdb::duckdb(
      dbdir = ":memory:",
      read_only = FALSE,
      bigint = "integer64",
      config = list(
        home_directory = "/opt/hpc/devtools/duckdb",
        extension_directory = "/opt/hpc/devtools/duckdb/extensions",
        secret_directory = secretDirectory,
        temp_directory = tempDirectory,
        threads = Sys.getenv("THREADS_LIMIT"),
        memory_limit = Sys.getenv("HPC_MAX_RAM"),
        allow_unsigned_extensions = "true",
        autoinstall_known_extensions = "true",
        allow_community_extensions = "true",
        allow_extensions_metadata_mismatch = "true",
        force_compression = "auto",
        autoload_known_extensions = "true",
        enable_optimizer = "true"
      )
    ),
    timezone_out = "America/Sao_Paulo",
    map = "data.frame",
    arrow = TRUE
  )
  
  # Guarda a conexao com o banco de dados
  options::define_option(
    option = "duckdbConnection",
    desc = "Conexão com o duckdb",
    default = duckdbConnection,
    envir = .GlobalEnv
  )
  
  # Atribui como variavel global
  assign("duckdbConnection", value = duckdbConnection, envir = .GlobalEnv)
  
  # Configuracoes do duckdb
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET PRESERVE_INSERTION_ORDER = FALSE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET ENABLE_OBJECT_CACHE = TRUE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET PRESERVE_INSERTION_ORDER = FALSE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET ENABLE_OBJECT_CACHE = TRUE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET EXTENSION_DIRECTORY = '/opt/hpc/devtools/duckdb/extensions';", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET CUSTOM_EXTENSION_REPOSITORY = 'https://raw.githubusercontent.com/JoaoSabby/duckdb_extensions/main';", .con = duckdbConnection))
  
  tempDirSpill <- glue::glue("{tempdir()}/duckdb_spill")
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET TEMP_DIRECTORY = {tempDirSpill};", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET THREADS = {Sys.getenv('THREADS_LIMIT')};", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET MEMORY_LIMIT = {Sys.getenv('HPC_MAX_RAM')};", .con = duckdbConnection))

  # Carrega extencoes
  Sys.setenv(QUERY_FARM_TELEMETRY_OPT_OUT = "1")
  
  # Extensoes duckdb
  extensoes <- c(
    "quack",
    "oracle",
    "oraduck",
    "finetype",
    "parquet",
    "excel",
    "encodings",
    "httpfs",
    "units",
    "toml",
    "stats_duck",
    "nanoarrow",
    "mlpack",
    "markdown",
    "json_schema",
    "json",
    "finetype",
    "decimal_arithmetic",
    "compression_fs",
    "fts",
    "yaml",
    "infera",
    "nanoarrow",
    "pdf",
    "compression_fs"
  )
  for(extension in extensoes){
    DBI::dbExecute(duckdbConnection, glue::glue("LOAD {extension}"))
  }
  
  # Conexao com Oracle com extension oraduck
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET ORADUCK_CONNECTION (
        TYPE oraduck, 
        USER {DBI::dbQuoteString(duckdbConnection, parSys$Username)}, 
        PASSWORD {DBI::dbQuoteString(duckdbConnection, parSys$Password)}, 
        DSN {DBI::dbQuoteString(duckdbConnection, parSys$Dbname)}
      )
    ")
  )
  
  # Anexa o Oracle pela extensao oraduck como ora_bulk
  DBI::dbExecute(duckdbConnection, "ATTACH '' AS ora_bulk (TYPE oraduck, SECRET ORADUCK_CONNECTION)")
  
  # Conexao com Oracle com extension oracle
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET ORACLE_CONNECTION (
        TYPE oracle, 
        USER {DBI::dbQuoteString(duckdbConnection, parSys$Username)}, 
        PASSWORD {DBI::dbQuoteString(duckdbConnection, parSys$Password)}, 
        SERVICE {DBI::dbQuoteString(duckdbConnection, parSys$Dbname)},
        WALLET_PATH '{Sys.getenv('TNS_ADMIN')}'
      )
    ")
  )
  
  # Anexa o Oracle pela extensao oracle como ora
  DBI::dbExecute(duckdbConnection, "ATTACH '' AS ora (TYPE oracle, SECRET ORACLE_CONNECTION)")
  
  DBI::dbGetQuery(
    conn = duckdbConnection,
    statement = glue::glue("PRAGMA version")
  )
  
  
  # Registra o token do cliente Quack, lido do ambiente de execucao
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET QUACK_DUCKDB (
        TYPE quack,
        TOKEN {DBI::dbQuoteString(duckdbConnection, Sys.getenv('QUACK_SERVER_TOKEN'))},
        SCOPE 'quack:localhost:9494'
      )
    ")
  )

  # Anexa o banco nativo do DuckDB, servido pelo Quack, como dk
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = "ATTACH 'quack:localhost:9494' AS dk (TYPE quack, SECRET QUACK_DUCKDB)"
  )

  # Anexa o banco local em memoria como im
  DBI::dbExecute(conn = duckdbConnection, statement = "ATTACH ':memory:' AS im")

  # Anexa o banco local em memoria dos dados em Arrow como arrow
  DBI::dbExecute(conn = duckdbConnection, statement = "ATTACH ':memory:' AS arrow")

  # Retorna o ponteiro de conexao ativo para controle de sessao
  return(invisible(duckdbConnection))
}
####
## Fim
# 

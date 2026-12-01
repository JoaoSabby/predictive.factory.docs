#' @title Conexao Persistente Duckplyr para Arquivo DuckDB
#' 
#' @usage DuckdbConnection(storagePath)
#' 
#' @description Configura o backend do duckplyr para persistencia direta em arquivo
#' 
#'   binario DuckDB localizado no diretorio especificado do sistema de arquivos
#' @details Redireciona a conexao global do duckplyr para um arquivo fisico em disco,
#'   garantindo que todas as operacoes de escrita sejam gravadas no formato
#'   transacional nativo do DuckDB
#'   
#' @param storagePath String contendo o caminho absoluto ou relativo para o arquivo
#'   de banco de dados com extensao .duckdb
#'   
#' @return Objeto de conexao DBIConnection vinculado ao arquivo persistente
#' 
#' @seealso \url{https://duckplyr.tidyverse.org/}
#' 
#' @references
#' Wickham, H., & Muller, K. (2024). duckplyr: A DuckDB Powered dplyr Backend
#' \url{https://duckplyr.tidyverse.org/}
#' @examples
#' \dontrun{
#' con <- DuckdbConnection("/soft/bdq/data/ufrgs/gpc.duckdb")
#' }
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
  
  # Pasta de storage
  fs::dir_create(path = storagePath, recurse = TRUE)
  
  # Pasta temporaria
  tempDirectory <- file.path(tempdir(), "duckdb")
  fs::dir_create(path = tempDirectory, recurse = TRUE)
  
  # Secretes directory
  secretDirectory <- file.path(storagePath, "secrets")
  fs::dir_create(path = secretDirectory, recurse = TRUE)
  
  # Cria conexao c
  duckdbConnection <- DBI::dbConnect(
    drv = duckdb::duckdb(
      dbdir = file.path(storagePath, "duckdb"),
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
  map(
    .x = c(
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
    ),
    .f = function(extension, duckdbConnection){
      DBI::dbExecute(duckdbConnection, glue::glue("LOAD {extension}"))
    },
    duckdbConnection = duckdbConnection
  ) |> invisible()
  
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
  
  # Conecta ao Oracle como ora e testa a leitura.
  dbExecute(duckdbConnection, "ATTACH '' AS B (TYPE oraduck, SECRET ORADUCK_CONNECTION)")
  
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
  
  # Conecta ao Oracle como ora e testa a leitura.
  dbExecute(duckdbConnection, "ATTACH '' AS O (TYPE oracle, SECRET ORACLE_CONNECTION)")
  
  DBI::dbGetQuery(
    conn = duckdbConnection,
    statement = glue::glue("PRAGMA version")
  )
  
  
  # Iniciar o servidor Quack na porta 9494
  quackServer <- DBI::dbGetQuery(
    conn = duckdbConnection,
    statement = glue::glue("
      CALL quack_serve(
        'quack:localhost:9494',
        token = {dbQuoteString(duckdbConnection, 'DD8719DB566653EF27B9C279C186711F')}
      )
    ")
  )
  
  # Registrar o token de autenticação no DuckDB
  dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET QUACK_DUCKDB (
        TYPE quack,
        TOKEN {dbQuoteString(duckdbConnection, 'DD8719DB566653EF27B9C279C186711F')},
        SCOPE 'quack:localhost:9494'
      )
   ")
  )
  
  # Anexar o banco remoto
  DBI::dbExecute(
    conn = duckdbConnection, 
    statement = glue::glue("
      ATTACH 'quack:localhost:9494' AS Q (TYPE quack, SECRET QUACK_DUCKDB)
    ")
  )
  
  # Retorna o ponteiro de conexao ativo para controle de sessao
  return(invisible(duckdbConnection))
}
####
## Fim
# 

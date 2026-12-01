#' Conexao com o banco de dados MySQL
#'
#' @return
#' @export
#'
#' @examples
ConexaoDB <- function(){
  
  # Retorna conexão existente
  if(exists("conexaoDB") && ((as.character(class(conexaoDB))) == 'OraConnection') && (parSys$DB == "Oracle")){
    # Retorna conexao
    return(conexaoDB)
  }
  
  # Se possui conexao aberta em outro banco de dados ou nao reconhecida
  if(exists("conexaoDB")){
    # Desconecta do banco
    try(DbDisconnectAll(), silent = TRUE)
  }
  
  # Cria conexao com banco de dados
  conexaoDB <<- tryCatch(
    expr = DBI::dbConnect(
      drv = ROracle::Oracle(
        unicode_as_utf8 = FALSE,
        sparse = FALSE,
        ora.attributes = FALSE,
        ora.objects = FALSE,
        interruptible = FALSE
      ),
      dbname = parSys$Dbname,
      username = parSys$Username,
      password = parSys$Password,
      prefetch = TRUE,
      bulk_read = 250000L,
      bulk_write = 250000L,
      stmt_cache = 1000L,
      external_credentials = FALSE, 
      sysdba = FALSE
    ),
    error = function(erro){
      stop(glue::glue("
        ERRO FATAL ao criar a conexão com Oracle database
        ---------------
        {erro$message}"
      ), call. = TRUE)
    }
  )
  
  # Busca script de configuracao da sessao olap
  configSessionOLAP <- paste0(readLines(Sys.getenv("R_ORACLE_OLAP_SESSION")), collapse = "\n")
  
  # Se NAO esta no console do RStudio
  if(!rstudioapi::isAvailable()){  
      
    # Configuracoes de otimizacao da sessao
    tryCatch(
      expr = DBI::dbGetQuery(
        conn = conexaoDB, 
        statement = configSessionOLAP
      ),
      error = function(erro) {
        stop(glue::glue("
          ERRO FATAL ao configurar a conexão com Oracle database
          ---------------
          {erro$message}"
        ), call. = TRUE)
      }
    )
  }    
  
  # Retorna conexao com banco de dados
  return(conexaoDB)
}
####
## Fim
#


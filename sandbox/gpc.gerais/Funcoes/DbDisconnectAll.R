#' Desconecta todas as conexoes abertas na instancia entre o R e o Oracle
#'
#' @examples
DbDisconnectAll <- function(){
  
  # Busca conexoes em aberto
  conexoesAbertas <- tryCatch(
    expr = DBI::dbListConnections(ROracle::Oracle()),
    error = function(e) list() # Se o driver falhar, assume lista vazia
  )
  
  # Varre e encerra cada uma delas
  for(conexaoZumbi in conexoesAbertas){
    try(lapply(DBI::dbListResults(conexaoZumbi), DBI::dbClearResult), silent = TRUE)
    try(DBI::dbDisconnect(conexaoZumbi), silent = TRUE)
  }
  
  # Limpa endereco de conexao
  suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
  
  # Retorna sucesso invisivel
  return(invisible(TRUE))
}
####
## Fim
#
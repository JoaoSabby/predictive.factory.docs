#' Cria o arquivo RUNNING.lock na pasta da execucao 
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @details
#' O arquivo indica que o pipeline esta em andamento e 
#' registra informacoes basicas de auditoria, como horario 
#' de inicio e usuario
#'
#' @return Invisivel. Cria o arquivo RUNNING.lock
CreateRunLock <- function(runPath){
  
  # Define o caminho completo do arquivo de lock
  lockPath <- file.path(runPath, "_RUNNING.lock")
  
  mensagem <- str_c(
    "status=running\n",
    str_c("iniciou=", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n"),
    str_c("usuario=", Sys.getenv("USER"), "\n")
  )
  
  # Escreve o conteudo do arquivo com informacoes de execucao
  writeLines(
    # Vetor de texto com status, horario de inicio e usuario
    text = mensagem,
    # Caminho onde o arquivo sera criado
    con = lockPath
  )
  
  cli_alert_success(mensagem)
  
  # Retorna sucesso invisivel
  return(invisible(mensagem))
}
####
## Fim
#
#' Log de tratamento de excecoes
#'
#' @param mensagem 
#'
#' @return
#' @export
#'
#' @examples
Log <- function(...){
  
  argumentos <- list(...)
  
  # Monta mensagem
  mensagem <- str_c(str_c(unlist(argumentos), collapse = ""), format(Sys.time(), "%Y-%m-%d %H:%M:%S:"))

  # Grava log
  data.table::fwrite(
    x = as_tibble(mensagem),
    file = file.path(Sys.getenv("DirLog"), str_c("/Log_", str_remove_all(Sys.Date(), "-"), ".log")),
    append = TRUE,
    col.names = FALSE
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#

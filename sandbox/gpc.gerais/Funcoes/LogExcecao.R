#' Log de tratamento de excecoes
#'
#' @param mensagem 
#'
#' @return
#' @export
#'
#' @examples
LogExcecao <- function(...){
  
  argumentos <- list(...)
  
  # Monta mensagem
  mensagem <- str_c(unlist(argumentos), collapse = "")
  
  projeto <- getwd() |> str_sub(22)
  
  # Grava log
  data.table::fwrite(
    x = as_tibble(mensagem),
    file = str_c(parSys$DirLog, projeto, "/LogExcecao_", str_remove_all(Sys.Date(), "-"),".log"),
    append = TRUE,
    col.names = FALSE
  )
  
  # Funcao sem retorno
  invisible()
  
}
####
## Fim
#

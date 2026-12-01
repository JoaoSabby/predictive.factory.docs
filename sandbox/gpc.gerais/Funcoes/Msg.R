#' Mensagem
#'
#' @param ... 
#' @param tipo 
#'
#' @return
#' @export
#'
#' @examples
Msg <- function(..., tipo = "print"){
  
  argumentos <- list(...)
  
  # Extrai mensage
  mensagem <- paste0("\n", paste0(unlist(argumentos), collapse = ""), "\n", collapse = "") 
  
  # Se gera log da mensagem
  if(tipo == "log"){
    LogExcecao(mensagem)
  } 
  
  # Se exibe mensagem
  if(tipo ==  "print"){
    cat(mensagem)
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#

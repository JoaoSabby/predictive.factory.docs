#' Mensagem de erro de parametro nao informado
#'
#' @param parametro 
#'
#' @return
#' @export
#'
#' @examples
ErroParametroNaoInformado <- function(parametro){

  #### Validacao dos parametros ####
  if(missing(parametro)){
    ErroParametroNaoInformado("parametro")
  }
  
  #### Processamento ####
  stop(paste0("Parametro ", parametro, " nao informado!"))
}
####
## Fim
#

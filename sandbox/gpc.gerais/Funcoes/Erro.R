#' Indica se houve erro 
#'
#' @param param 
#'
#' @return
#' @export
#'
#' @examples
Erro <- function(param){
 any(class(param) == "try-error") 
}
####
## Fim
#

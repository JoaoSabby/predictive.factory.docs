#' Adiciona bind variables em queries quando uso do dbplyr
#'
#' @param bindVariable 
#'
#' @returns
#' @export
#'
#' @examples
DbBindVariables <- function(bindVariable) {
  sql(paste0("']' || \"", bindVariable, "\" || q'['"))
}
####
## Fim
# 

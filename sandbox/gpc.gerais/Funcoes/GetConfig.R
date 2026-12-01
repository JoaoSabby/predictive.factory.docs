#' Busca configuracao global
#'
#' @param configName 
#' @param default 
#'
#' @returns
#' @export
#'
#' @examples
GetConfig <- function(configName, default = NULL){
  
  # Resultado
  configuracao <- tryCatch(
    expr = suppressWarnings(
      options::opt(
        x = configName,
        default = default,
        env = .GlobalEnv
      )
    ),
    error = function(e){
      default
    }
  )
  
  # Retorna a configuracao ou o default
  return(configuracao)
}
####
## Fim
# 

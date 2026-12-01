#' Calcula quantidade de meses
#'
#' @param dataInicial 
#' @param dataFinal 
#'
#' @return
#' @export
#'
#' @examples
QtdMeses <- function(dataInicial, dataFinal){
 
  #### Valida parametros ####
  if(missing("dataInicial")){
    ErroParametroNaoInformado("dataInicial")
  }
  if(missing("dataFinal")){
    ErroParametroNaoInformado("dataFinal")
  }
  if(is.na(dataInicial) || is.na(dataFinal)){
    # Retorno da funcao
    return(NA)
  }
  if(dataFinal < dataInicial){
    stop("Data final nao pode ser inferior a data inicial!")
  }

  # Quantidade de meses
  meses <- as.integer(round((ymd(dataFinal) - ymd(dataInicial)) / 365L * 12L, 0) + 1L)

  # Retorno da funcao
  return(meses) 
}
####
## Fim
#
#' Wrapper para tipagem de datas puras
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote para padronizar colunas de tempo
#' DbCast(
#'   Data = DbCastToDate()
#' )
#' 
#' # Uso inline convertendo funcoes nativas do banco
#' mutate(
#'   Data = !!DbCastToDate(Data)
#' )
#' }
DbCastToDate <- function(expressaoAlvo = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  if(is.name(capturaAlvo)){
    
    # Ajusta expressao alvo
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "date", 
    expressaoAlvo = expressaoAlvo
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
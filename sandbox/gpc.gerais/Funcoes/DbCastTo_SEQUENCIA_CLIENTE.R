#' Wrapper especifico para tipagem padrao de SEQUENCIA_CLIENTE
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote omitindo o nome da coluna para tipar a chave primaria
#' DbCast(
#'   Cli = DbCastTo_SEQUENCIA_CLIENTE()
#' )
#' 
#' # Uso inline padronizando chaves estrangeiras durante a criacao
#' mutate(
#'   Cli = !!DbCastTo_SEQUENCIA_CLIENTE(Cli)
#' )
#' }
DbCastTo_SEQUENCIA_CLIENTE <- function(expressaoAlvo = NULL){
  
  # Captura a expressao exatamente como foi digitada na tela
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Injeta a expressao capturada dinamicamente na funcao Integer ja construida
  resultado <- eval(
    bquote(
      DbCastToInteger(
        expressaoAlvo = .(capturaAlvo), 
        tamanho = 9
      )
    )
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
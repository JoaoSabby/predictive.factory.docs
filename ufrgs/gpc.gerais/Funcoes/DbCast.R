#' Modificar o data type de colunas na query Oracle SQL em lote
#'
#' @param .data O objeto do dbplyr (tbl)
#' @param ... Pares de nome da coluna = DbCastTo...()
#'
#' @return Objeto dbplyr com as colunas tipadas corretamente para o banco
#'
#' @examples
#' \dontrun{
#' \dontrun{
#' # Uso inline com o operador bang-bang (!!)
#' query <- Db("CLIENTE") |>
#'   mutate(
#'     Flag = !!DbCastToLogical(1),
#'     Ativo = !!DbCastToLogical(Ativo)
#'   )
#' 
#' # Uso em lote no final do script (sem o !!)
#' queryFinal <- query |>
#'   DbCast(
#'     Cli = DbCastToInteger(9),
#'     Valor = DbCastToDouble(15, 2)
#'   )
#' }
DbCast <- function(.data, ...){
  
  # Converte os argumentos dinamicos fornecidos em uma lista chamada regras
  regras <- list(...)
  
  # Inicializa uma lista vazia chamada querySQL para guardar as conversoes formatadas
  querySQL <- list()
  
  # Inicia um loop iterando sobre cada nome de coluna presente na lista regras
  for (coluna in names(regras)){
    
    # Extrai a regra da coluna atual e armazena no objeto regraAtual
    regraAtual <- regras[[coluna]]
    
    # Formata o nome da coluna com aspas duplas para o padrao SQL do Oracle
    nomeColunaSQL <- str_c('"', coluna, '"')
    
    # Aciona o motor central DbCastSQL reutilizando os metadados e o nome formatado
    querySQL[[coluna]] <- DbCastSQL(
      tipo = regraAtual$tipo, 
      expressaoAlvo = nomeColunaSQL, 
      tamanho = regraAtual$tamanho, 
      decimais = regraAtual$decimais
    )
  }
  
  # Aplica as instrucoes contidas na lista querySQL como um mutate na base original
  queryModificada <- .data |> 
    mutate(
      !!!querySQL
    )
  
  # Retorno da base com as colunas perfeitamente tipadas
  return(queryModificada)
}
####
## Fim
#

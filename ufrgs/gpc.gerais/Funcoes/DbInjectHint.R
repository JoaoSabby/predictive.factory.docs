#' @title Injetar Hint de Otimização em Consultas do Pacote dbplyr
#' 
#' @usage DbInjectHint(query, hint)
#' 
#' @description Modifica o código SQL gerado por um objeto tbl_lazy do pacote dbplyr
#' para incluir diretivas de otimização (hints) logo após a cláusula SELECT.
#' 
#' @details A injeção de hints é essencial para o ajuste de performance (tuning) 
#' reativo em bancos de dados corporativos. Esta função extrai a instrução SQL 
#' compilada, realiza a substituição textual injetando o hint fornecido na primeira 
#' ocorrência da palavra SELECT e reconstrói o objeto tbl_lazy. A manipulação 
#' assegura que o novo objeto possa prosseguir de forma nativa no pipeline do R. 
#' Recomenda-se que seja a última operação do pipeline antes da execução física.
#' 
#' @param query Objeto do tipo tbl_lazy criado a partir da função dplyr::tbl().
#' @param hint String contendo a diretiva de otimização SQL a ser inserida.
#' 
#' @return Retorna um objeto tbl_lazy referenciando a instrução SQL modificada.
#' @seealso dplyr::tbl, dbplyr::remote_query, dbplyr::sql
#' @references Oracle Database SQL Tuning Guide. Oracle Corporation.
#' 
#' @examples
#' \dontrun{
#'   queryBase <- dplyr::tbl(con, "CLIENTE")
#'   queryOtimizada <- DbInjectHint(queryBase, "/*+ GATHER_PLAN_STATISTICS */")
#'   dplyr::collect(queryOtimizada)
#' }
#' @export
DbInjectHint <- function(query, hint){
  
  # Extrair a conexao de banco de dados ativa no objeto tbl_lazy fornecido
  dbConnection <- query$src$con
  
  # Extrair a instrucao SQL bruta gerada internamente pelo pacote dbplyr
  originalSql <- dbplyr::remote_query(query)
  
  # Converter a instrucao SQL para o formato de caractere nativo da linguagem R
  textSql <- as.character(originalSql)
  
  # Injetar o hint logo apos a clausula SELECT ignorando maiusculas e minusculas
  modifiedSql <- sub(
    pattern = "^(?i)(\\s*SELECT\\s+)", 
    replacement = paste0("\\1", hint, " "), 
    x = textSql,
    perl = TRUE
  )
  
  # Reconstruir o objeto lazy com a nova query contendo a diretriz de otimizacao
  finalQuery <- dplyr::tbl(dbConnection, dbplyr::sql(modifiedSql))
  
  # Retornar o novo objeto dbplyr estruturado e modificado para avaliacao
  return(finalQuery)
}
####
## Fim
# 
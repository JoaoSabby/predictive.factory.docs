#' Verifica se existe registro para uma query
#'
#' @param tbl_lazy 
#'
#' @returns TRUE existe registro, FALSE nao existe registro
#' @export
#'
#' @examples
DbExists <- function(query_sql){
  
  # encapsula a instrucao extraida no bloco de conversao escalar do oracle
  existsRecord <- DbExecuteTemplate(
    fileTemplate = "query_exists_record.sql",
    tagsTemplate = list(
      tag_query_sql = sql_render(query_sql)
    )
  )
  
  # Converte para booleano
  existsRecord <- as.logical(existsRecord$EXISTS_RECORD[1])

  # Retorna se existe registro ou nao para query
  return(existsRecord)
}
####
## Fim
#
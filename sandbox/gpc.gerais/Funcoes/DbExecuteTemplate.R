#' Executa um template
#'
#' @param tagsTemplate 
#' @param template 
#'
#' @returns
#' @export
#'
#' @examples
DbExecuteTemplate <- function(fileTemplate, tagsTemplate){
  
  # Monta query script
  queryScript <- TemplateRender(
    fileTemplate = fileTemplate,
    tagsTemplate = tagsTemplate
  )
  
  # Resultado da query
  result <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue_sql(queryScript, .con = ConexaoDB())
  ) |> 
    mutate(
      across(
        .cols = where(is.character), 
        .fns = \(x) stringr::str_squish(stringr::str_remove_all(x, "[\r\n\"']"))
      )
    )

  # Retorna resultado
  return(result)
}
####
## Fim
# 
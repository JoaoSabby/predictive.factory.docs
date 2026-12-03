#' @title Substituição de Variáveis em Arquivo Modelo
#' 
#' @usage RenderTemplate(fileTemplate, tagsTemplate)
#' 
#' @description Lê o conteúdo de um arquivo de texto genérico (como scripts de controle
#' .ctl, scripts SQL ou arquivos de configuração) e substitui marcadores delimitados
#' por chaves, no formato \code{\{\{chave\}\}}, pelos respectivos valores informados.
#' 
#' @details A função processa a leitura integral do arquivo especificado em
#'   \code{fileTemplate}
#' e itera sobre o vetor ou lista nomeada \code{tagsTemplate}. A operação de mapeamento e
#' substituição textual pode ser formalizada matematicamente como uma composição de
#' transformações sobre o domínio textual:
#' \deqn{T_{i} = \mathrm{gsub}(\{\{k_i\}\}, v_i, T_{i-1})}
#' onde cada par \eqn{(k_i, v_i)} corresponde à chave e ao seu valor associado.
#'
#' @section Flow Chart: 
#' `r flow::flow_embed(flow::flow_view(TemplateRenderControlFileLoader), "TemplateRenderControlFileLoader")`
#' 
#' @param fileTemplate Vetor de caracteres (\code{character}) de comprimento 1 indicando o
#' caminho completo ou relativo para o arquivo modelo.
#' @param tagsTemplate Vetor de caracteres com elementos nomeados ou lista nomeada
#'   contendo
#' os pares chave-valor a serem aplicados na substituição.
#' 
#' @return Vetor de caracteres (\code{character}) contendo o texto resultante após a
#' aplicação de todas as substituições.
#' 
#' @seealso \code{\link[base]{readLines}}, \code{\link[base]{gsub}}
#' 
#' @examples
#' \dontrun{
#' conteudoProcessado <- RenderTemplate(
#'   fileTemplate = "oracle_control_file_loader.ctr", 
#'   tagsTemplate = c(
#'     table_name = "HISTORICO_CLIENTE"
#'   )
#' )
#' }
#' @importFrom glue glue
#'
#' @export
TemplateRender <- function(fileTemplate, tagsTemplate){
  
  # Validacao da estrutura do parametro de pares chave e valor
  if(is.null(names(tagsTemplate)) || any(names(tagsTemplate) == "")){ 
    stop("O parametro tagsTemplate deve ser um vetor ou lista nomeada.")
  }
  
  # Recuperacao do diretorio de templates configurado no ambiente
  dirTemplate <- Sys.getenv("R_DIR_TEMPLATE")
  
  # Validacao do preenchimento da variavel de ambiente do template
  if(dirTemplate == ""){ 
    stop("Variavel de ambiente R_DIR_TEMPLATE nao configurada.")
  }
  
  # Carrega o template
  templateContent <- TemplateRead(fileTemplate)
  
  # Extrai as tags e conteudos para objetos proprios
  list2env(tagsTemplate, envir = environment())
  
  # Substitui as tags pelos conteudos
  templateContent <- glue::glue(
    glue::glue("{templateContent}"),
    .open = "{{", 
    .close = "}}"
  )
  
  # Retorno do texto final com todas as tags substituidas
  return(templateContent)
}
####
## Fim
#

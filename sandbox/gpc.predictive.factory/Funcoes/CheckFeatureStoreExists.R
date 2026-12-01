#' @title Verificar a Existência da Feature Store para o Contexto
#'
#' @usage
#' CheckFeatureStoreExists(
#'   pipelineBegin,
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta a tabela `ML_FEATURE_STORE` para saber se os preditores já foram processados e
#' persistidos para a data de referência e as janelas informadas.
#'
#' @details
#' A busca usa a chave `DATA_REFERENCIA == dataFeatures`, `SUMMARY_WINDOW ==
#' summaryWindow` e `LANDMARK_WINDOW == landmarkWindow`, traduzida para SQL por
#' `dbplyr` e avaliada por `DbExists()` no banco Oracle.
#'
#' O resultado alimenta o argumento `skip` de `tar_skip()` nos pipelines de dados: quando
#' `TRUE`, a definição dos clientes válidos (em predição), a geração das lineages e
#' a consolidação da feature store são ignoradas.
#'
#' O argumento `pipelineBegin` não é usado no corpo da função. Ele existe para criar a
#' dependência entre o node de verificação e o node `pipelineBegin`, que é executado
#' em toda chamada de `tar_make()`. Assim, a verificação é refeita a cada execução.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(CheckFeatureStoreExists, prefix = "##", code = FALSE,
#'   narrow = TRUE), "CheckFeatureStoreExists_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CheckFeatureStoreExists, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "CheckFeatureStoreExists_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - abre ou reutiliza a conexão com o banco Oracle por meio de `Db()`.
#'
#' @param pipelineBegin Valor do node `pipelineBegin` (lista de metadados de
#'   inicialização). Usado apenas como dependência no grafo do `targets`.
#' @param dataFeatures Data de referência dos preditores (`Date` ou texto `"AAAA-MM-DD"`).
#' @param summaryWindow Inteiro com o número de meses de sumarização.
#' @param landmarkWindow Inteiro com o número de meses de profundidade histórica.
#'
#' @returns Vetor lógico de comprimento 1: `TRUE` quando já existem registros em
#'   `ML_FEATURE_STORE` para o contexto, `FALSE` caso contrário.
#'
#' @family Feature Store
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{BuildPipelinePredictionData}}, \code{\link[tarchetypes]{tar_skip}}
#'
#' @references
#' Hermann, J., & Del Balso, M. (2017). Meet Michelangelo: Uber's Machine Learning
#' Platform. Uber Engineering Blog.
#' \url{https://www.uber.com/blog/michelangelo-machine-learning-platform/}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: conexão Oracle disponível
#' featureStoreProcessed <- CheckFeatureStoreExists(
#'   pipelineBegin = list(),
#'   dataFeatures = as.Date("2025-10-01"),
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @export
CheckFeatureStoreExists <- function(
    pipelineBegin,
    dataFeatures,
    summaryWindow,
    landmarkWindow
){
  
  ## Consulta a ML_FEATURE_STORE
  # Verifica se ja processou o pipeline de features na data de referencia
  featureStoreProcessed <- Db("ML_FEATURE_STORE") |> 
    filter(
      (DATA_REFERENCIA  == dataFeatures),
      (SUMMARY_WINDOW   == summaryWindow),
      (LANDMARK_WINDOW  == landmarkWindow)
    ) |> 
    DbExists()
  
  ## Retorno do indicador de processamento
  # Retorna se ja processou as features para o contexto
  return(featureStoreProcessed)
}
####
## Fim
#

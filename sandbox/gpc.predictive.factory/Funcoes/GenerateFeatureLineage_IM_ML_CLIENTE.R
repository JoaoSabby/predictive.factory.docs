#' @title Gerar a Linhagem de Features de Dados Cadastrais do Cliente
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_CLIENTE(
#'   tabelaClientesValidos,
#'   sufixoTabela = "",
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow,
#'   dataFeaturesSummary,
#'   dataFeaturesSnapshot,
#'   dataFeaturesLandmark,
#'   dataFeaturesSnapshot
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Gera sexo e idade em anos completos de cada cliente da tabela `CLIENTE`, com a idade
#' calculada no último dia do mês de referência.
#'
#' @details
#' A idade é calculada em SQL:
#' \deqn{\mathrm{Idade} = \lfloor \mathrm{MB}(\mathrm{fim}(d), n) / 12 \rfloor}
#' em que \eqn{\mathrm{MB}} é `MONTHS_BETWEEN`, \eqn{d} é `dataFeatures` e \eqn{n} é
#' `DATA_NASC_FUND`.
#'
#' A consulta não é restrita aos clientes válidos: a tabela de saída contém todos os
#' registros de `CLIENTE`. A restrição à população ocorre na junção à esquerda feita por
#' `Generate_IM_ML_FEATURE_STORE()`.
#'
#' A função segue o contrato comum das lineages: registra
#' `on.exit(TerminateNodeRun())`, monta o nome da tabela de saída `IM_ML_CLIENTE_{SUFIXO}`,
#' executa a consulta no Oracle por meio de `dbplyr` e grava o resultado com
#' `DbCreateTableMemoryFromQuery()`, que remove a tabela anterior de mesmo nome. A função
#' é descoberta pelos pipelines de dados por meio do prefixo
#' `GenerateFeatureLineage_IM_ML_` e executada uma vez para treino e uma vez para
#' predição.
#'
#' ::: {.callout-important}
#' <i class="fa-solid fa-circle-exclamation"></i> **Expressão SQL com Defeito:**
#' No texto passado a `glue_sql()`, o nome `dataFeatures` aparece seguido de uma chave de
#' fechamento, sem a chave de abertura correspondente. O `glue` mantém o trecho literal, e
#' o Oracle recebe o nome da variável e a chave como texto SQL, o que constitui uma
#' expressão inválida. Por isso, o valor de `dataFeatures` não é interpolado e a criação da
#' tabela falha.
#' :::
#'
#' Os argumentos `tabelaClientesValidos`, `dataFeatures`, `summaryWindow`,
#' `landmarkWindow`, `dataFeaturesSummary`, `dataFeaturesSnapshot`,
#' `dataFeaturesLandmark`, `dataFeaturesSnapshot` não são usados no corpo da função; existem
#' para manter a assinatura comum chamada por `tar_map()`.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_CLIENTE,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_CLIENTE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_CLIENTE,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_CLIENTE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_CLIENTE_{SUFIXO}` no Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+---------------------------------------------------+
#' | Elemento            | Valor                                             |
#' +=====================+===================================================+
#' | Tabelas de origem   | `CLIENTE`                                         |
#' +---------------------+---------------------------------------------------+
#' | Filtro de período   | nenhum; a idade usa o fim do mês de `dataFeatures` |
#' +---------------------+---------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                               |
#' +---------------------+---------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                           |
#' +---------------------+---------------------------------------------------+
#' | Tabela de saída     | `IM_ML_CLIENTE_{SUFIXO}`                          |
#' +---------------------+---------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------+--------------------------------------------------------------+
#' | Coluna              | Descrição                                                    |
#' +=====================+==============================================================+
#' | `SEQUENCIA_CLIENTE` | Identificador do cliente                                     |
#' +---------------------+--------------------------------------------------------------+
#' | `Sexo`              | Sexo cadastral (`SEXO`); texto de um caractere               |
#' +---------------------+--------------------------------------------------------------+
#' | `Idade`             | Idade em anos completos no fim do mês de referência; inteiro |
#' +---------------------+--------------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`. Não utilizado no corpo da função.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `""`, sobrescrito pelos pipelines.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`. Não
#'   utilizado no corpo da função.
#' @param summaryWindow Inteiro com o número de meses da janela de agregação. Não
#'   utilizado no corpo da função.
#' @param landmarkWindow Inteiro com o número de meses da janela histórica. Não utilizado
#'   no corpo da função.
#' @param dataFeaturesSummary Data inicial da janela de agregação, no formato
#'   `"AAAA-MM-DD"`. Não utilizado no corpo da função.
#' @param dataFeaturesSnapshot Data final da janela de agregação, no formato `"AAAA-MM-DD"`.
#'   Não utilizado no corpo da função.
#' @param dataFeaturesLandmark Data inicial da janela histórica, no formato
#'   `"AAAA-MM-DD"`. Não utilizado no corpo da função.
#'
#' @param featureGenerationProcessed Valor lógico de comprimento 1. Quando `TRUE`, a
#'   geração de features do contexto já está no Oracle Database; a função apenas
#'   devolve o nome da tabela, sem executar o SQL (padrão: `FALSE`).
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela criada
#'   (`IM_ML_CLIENTE_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Oracle Database SQL Language Reference: MONTHS_BETWEEN e LAST_DAY.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/}
#'
#' glue: Interpreted String Literals, glue_sql.
#' \url{https://glue.tidyverse.org/reference/glue_sql.html}
#'
#' Oracle Database In-Memory Guide.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: conexão Oracle e tabela de clientes válidos criadas
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_CLIENTE(
#'   tabelaClientesValidos = "IM_ML_CLIENTES_VALIDOS_TREINO",
#'   sufixoTabela = "TREINO",
#'   dataFeatures = "2025-10-01",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   dataFeaturesSummary = "2025-05-01",
#'   dataFeaturesSnapshot = "2025-10-31",
#'   dataFeaturesLandmark = "2022-11-01"
#' )
#' }
#'
#' @export
GenerateFeatureLineage_IM_ML_CLIENTE <- function(
    tabelaClientesValidos,
    sufixoTabela = "",
    dataFeatures,
    summaryWindow,
    landmarkWindow,
    dataFeaturesSummary,
    dataFeaturesSnapshot,
    dataFeaturesLandmark,
    featureGenerationProcessed = FALSE
){
  
  ## Registro da finalizacao de seguranca
  # Define finalizacao da execucao
  on.exit(TerminateNodeRun())
  
  ## Definicao do nome da tabela
  # Sufixo em maiusculo
  sufixoTabela <- str_to_upper(sufixoTabela[1])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_CLIENTE_", str_to_upper(sufixoTabela))

  ## Reaproveitamento da geracao de features do contexto
  # Quando o contexto ja foi publicado no Oracle, o SQL nao e executado; a
  # composicao da feature store carrega os dados do DuckDB fisico
  if(isTRUE(featureGenerationProcessed)){
    return(invisible(tabelaFeature))
  }

  ## Variaveis do bloco PL/SQL do CTAS
  # Os valores entram na query por DbBindVariables(), o que mantem o SQL
  # renderizado identico entre meses e permite comparar as lineages
  bindVariables <- tibble(
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow,
    dataFeaturesSummary = dataFeaturesSummary,
    dataFeaturesSnapshot = dataFeaturesSnapshot,
    dataFeaturesLandmark = dataFeaturesLandmark
  )
  
  ## Calculo de sexo e idade
  # Gera preditores da tabela CLIENTE
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("CLIENTE") |> 
    mutate(
      # Idade em anos completos no ultimo dia do mes de referencia das features
      # A data de referencia entra como variavel do bloco PL/SQL do CTAS
      Idade = !!sql(str_c(
        "TRUNC(MONTHS_BETWEEN(LAST_DAY(", DbBindVariables("dataFeatures"), "), ",
        "TO_DATE(DATA_NASC_FUND, 'YYYY-MM-DD')) / 12)"
      ))
    ) |> 
    select(SEQUENCIA_CLIENTE, Sexo = SEXO, Idade) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      Sexo = DbCastToCharacter(1L),
      Idade = DbCastToInteger(4L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_CLIENTE",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Retorna sucesso invisivel
  return(invisible(tabelaFeature))
}
####
## Fim
#

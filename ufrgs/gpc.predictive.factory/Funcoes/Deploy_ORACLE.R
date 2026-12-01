#' @title Disponibilizar os Resultados da Execução no Oracle Database
#'
#' @usage
#' Deploy_ORACLE(modelRegistry)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Copia do DuckDB nativo (`dk`) para o Oracle Database as linhas do modelo preditivo
#' e das gerações de features que ele usa, tornando os resultados disponíveis aos
#' consumidores corporativos. Na Predictive Factory, deploy designa essa
#' disponibilização no Oracle.
#'
#' @details
#' A escrita usa o catálogo `ora_bulk` (extensão `oraduck`), adequado a cargas em lote; as
#' verificações de existência usam o catálogo `ora` (extensão `oracle`). Os
#' identificadores são os definitivos de `dk`: o Oracle não possui identity nas tabelas
#' `ML_FEATURE_GENERATION` e `ML_MODEL_REGISTRY` e recebe os valores atribuídos pelas
#' sequences do DuckDB.
#'
#' A ordem de carga respeita as chaves estrangeiras:
#'
#' 1. Gerações de features referenciadas pelo modelo (treino, em
#'     `ML_MODEL_REGISTRY`, e predição, em `ML_MODEL_PREDICTION`) ausentes no Oracle,
#'     com sua lineage e sua feature store.
#' 1. `ML_MODEL_REGISTRY`.
#' 1. `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT` e `ML_MODEL_PREDICTION`.
#'
#' Cada tabela é copiada somente quando o Oracle ainda não possui linhas do modelo ou
#' da geração correspondente. Esse teste por tabela torna a função reexecutável: após
#' uma falha parcial, uma nova chamada com o mesmo `modelRegistry` completa as tabelas
#' restantes.
#'
#' ::: {.callout-note}
#' **Gerações reaproveitadas:** quando a geração de features já existia no Oracle
#' (`featureGenerationProcessed = TRUE`), nem a geração nem sua feature store são
#' copiadas novamente.
#' :::
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Deploy_ORACLE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Deploy_ORACLE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Deploy_ORACLE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Deploy_ORACLE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio experimental.
#'
#' @section Efeitos Colaterais:
#' - insere linhas nas tabelas `ML_*` do Oracle Database.
#'
#' @param modelRegistry Inteiro com o identificador definitivo do modelo, devolvido
#'   por `ConsolidateTables_ML()`.
#'
#' @returns Vetor de caracteres, invisível, com as tabelas copiadas para o Oracle.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{ConsolidateTables_ML}}, \code{\link{DeleteModelRun}},
#'   \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB. ATTACH and DETACH Statements.
#' \url{https://duckdb.org/docs/sql/statements/attach}
#'
#' Oracle. Database SQL Language Reference 19c: INSERT.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/INSERT.html}
#'
#' @examples
#' \dontrun{
#' Deploy_ORACLE(modelRegistry = 42L)
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom glue glue
#'
#' @export
Deploy_ORACLE <- function(modelRegistry){
  ## Geracoes de features do modelo
  # Geracao de treino (registro) e de predicao (predicoes)
  idsGeracao <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT ID_ML_FEATURE_GENERATION FROM dk.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = ?
      UNION
      SELECT DISTINCT ID_ML_FEATURE_GENERATION FROM dk.ML_MODEL_PREDICTION WHERE ID_ML_MODEL_REGISTRY = ?
    ",
    params = list(as.integer(modelRegistry), as.integer(modelRegistry))
  )$ID_ML_FEATURE_GENERATION
  tabelasCopiadas <- character(0L)

  ## Carga das geracoes ausentes no Oracle
  # Geracao, lineage e feature store
  for(idGeracao in idsGeracao){
    for(tabela in c("ML_FEATURE_GENERATION", "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE")){
      # Copia somente quando o Oracle nao possui linhas da geracao
      existeOracle <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = glue::glue("SELECT COUNT(*) > 0 AS EXISTE FROM (SELECT 1 FROM ora.{tabela} WHERE ID_ML_FEATURE_GENERATION = ? LIMIT 1)"),
        params = list(as.integer(idGeracao))
      )$EXISTE
      if(!isTRUE(existeOracle)){
        DBI::dbExecute(
          conn = DuckdbConnection(),
          statement = glue::glue("INSERT INTO ora_bulk.{tabela} BY NAME SELECT * FROM dk.{tabela} WHERE ID_ML_FEATURE_GENERATION = ?"),
          params = list(as.integer(idGeracao))
        )
        tabelasCopiadas <- c(tabelasCopiadas, tabela)
      }
    }
  }

  ## Carga do modelo
  # Registro, target, artefatos e predicoes, na ordem das chaves estrangeiras
  for(tabela in c("ML_MODEL_REGISTRY", "ML_MODEL_TARGET", "ML_MODEL_ARTIFACT", "ML_MODEL_PREDICTION")){
    # Copia somente quando o Oracle nao possui linhas do modelo
    existeOracle <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = glue::glue("SELECT COUNT(*) > 0 AS EXISTE FROM (SELECT 1 FROM ora.{tabela} WHERE ID_ML_MODEL_REGISTRY = ? LIMIT 1)"),
      params = list(as.integer(modelRegistry))
    )$EXISTE
    if(!isTRUE(existeOracle)){
      DBI::dbExecute(
        conn = DuckdbConnection(),
        statement = glue::glue("INSERT INTO ora_bulk.{tabela} BY NAME SELECT * FROM dk.{tabela} WHERE ID_ML_MODEL_REGISTRY = ?"),
        params = list(as.integer(modelRegistry))
      )
      tabelasCopiadas <- c(tabelasCopiadas, tabela)
    }
  }

  ## Retorno
  # Retorna as tabelas copiadas
  return(invisible(unique(tabelasCopiadas)))
}
####
## Fim
#

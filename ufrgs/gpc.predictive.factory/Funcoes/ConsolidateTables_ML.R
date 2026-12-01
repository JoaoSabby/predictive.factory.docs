#' @title Consolidar as Publicações da Execução no DuckDB Físico
#'
#' @usage
#' ConsolidateTables_ML()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Transfere para o DuckDB físico (`dk`) as linhas publicadas no DuckDB em memória
#' (`im`) durante a execução, troca os identificadores provisórios pelos definitivos
#' das sequences de `dk` e devolve os identificadores definitivos do modelo e das
#' gerações de features.
#'
#' @details
#' A consolidação ocorre em uma única transação de `dk`, após o `tar_make()` e a
#' publicação dos logs (`RunPipeline()`):
#'
#' 1. **Gerações de features**: para cada linha de `im.ML_FEATURE_GENERATION` com
#'     identificador provisório (negativo), procura a chave natural em `dk`. Se existe
#'     (execução anterior interrompida antes do deploy), reaproveita o identificador e
#'     remove de `dk` a lineage e a feature store dessa geração; se não existe, insere
#'     a geração em `dk` e obtém o identificador da sequence com `RETURNING`.
#' 1. **Modelo**: insere o registro provisório (`0`) em `dk.ML_MODEL_REGISTRY`, com a
#'     geração de treino já convertida, e obtém o identificador com `RETURNING`.
#' 1. **Tabelas dependentes**: copia para `dk` a lineage e a feature store apenas das
#'     gerações novas (as reaproveitadas já estão em `dk`) e todas as linhas do target,
#'     dos artefatos e das predições. A troca dos identificadores é feita na própria
#'     leitura de `im`, por `SELECT * REPLACE (...)` com um mapa
#'     provisório → definitivo escrito como `VALUES`.
#'
#' As tabelas de `im` não são alteradas: o DuckDB permite que uma transação grave em
#' um único banco anexado, e toda a escrita da consolidação ocorre em `dk`.
#'
#' ```{mermaid}
#' sequenceDiagram
#'   participant IM as im (memória)
#'   participant D as d (DuckDB físico)
#'   IM->>D: INSERT ML_FEATURE_GENERATION ... RETURNING ID
#'   Note over IM,D: mapa provisório → definitivo
#'   IM->>D: INSERT ML_MODEL_REGISTRY ... RETURNING ID
#'   IM->>D: INSERT BY NAME SELECT * REPLACE (mapa) tabelas dependentes
#' ```
#'
#' Em caso de erro, a transação é desfeita (`ROLLBACK`) e o erro é propagado; as
#' tabelas de `im` permanecem disponíveis para diagnóstico até a próxima execução.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(ConsolidateTables_ML, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ConsolidateTables_ML_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConsolidateTables_ML, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "ConsolidateTables_ML_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio experimental.
#'
#' @section Efeitos Colaterais:
#' - insere linhas nas tabelas `ML_*` de `dk`.
#'
#' @returns Lista com `modelRegistry` (inteiro) e `featureGeneration` (vetor de
#'   inteiros com os identificadores definitivos das gerações da execução).
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{InitializeTables_ML}}, \code{\link{Deploy_ORACLE}},
#'   \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB. INSERT Statement: RETURNING Clause.
#' \url{https://duckdb.org/docs/sql/statements/insert#returning-clause}
#'
#' DuckDB. Transaction Management.
#' \url{https://duckdb.org/docs/sql/statements/transactions}
#'
#' @examples
#' \dontrun{
#' idsDefinitivos <- ConsolidateTables_ML()
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute dbBegin dbCommit dbRollback
#' @importFrom glue glue
#'
#' @export
ConsolidateTables_ML <- function(){
  ## Abertura da transacao em d
  # Desfaz tudo em caso de erro
  DBI::dbBegin(DuckdbConnection())
  transacaoConfirmada <- FALSE
  on.exit(if(!transacaoConfirmada) DBI::dbRollback(DuckdbConnection()), add = TRUE)

  ## Geracoes de features
  # Geracoes provisorias da execucao
  geracoes <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW
      FROM im.ML_FEATURE_GENERATION WHERE ID_ML_FEATURE_GENERATION < 0
    "
  )
  # Mapa provisorio -> definitivo (linha sentinela evita VALUES vazio)
  mapaProvisorio <- -1L
  mapaDefinitivo <- -1L
  for(i in seq_len(nrow(geracoes))){
    # Geracao ja existente em d pela chave natural
    idDefinitivo <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = "
        SELECT ID_ML_FEATURE_GENERATION FROM dk.ML_FEATURE_GENERATION
        WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
      ",
      params = list(geracoes$DATA_REFERENCIA[i], geracoes$LANDMARK_WINDOW[i], geracoes$SUMMARY_WINDOW[i])
    )$ID_ML_FEATURE_GENERATION
    if(length(idDefinitivo) > 0L){
      # Remove de d a lineage e a feature store que serao substituidas
      for(tabela in c("ML_FEATURE_LINEAGE", "ML_FEATURE_STORE")){
        DBI::dbExecute(
          conn = DuckdbConnection(),
          statement = glue::glue("DELETE FROM dk.{tabela} WHERE ID_ML_FEATURE_GENERATION = ?"),
          params = list(as.integer(idDefinitivo[1L]))
        )
      }
    } else {
      # Insere a geracao em d e obtem o identificador da sequence
      idDefinitivo <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = "
          INSERT INTO dk.ML_FEATURE_GENERATION BY NAME
          SELECT * EXCLUDE (ID_ML_FEATURE_GENERATION) FROM im.ML_FEATURE_GENERATION
          WHERE ID_ML_FEATURE_GENERATION = ?
          RETURNING ID_ML_FEATURE_GENERATION
        ",
        params = list(geracoes$ID_ML_FEATURE_GENERATION[i])
      )$ID_ML_FEATURE_GENERATION
    }
    mapaProvisorio <- c(mapaProvisorio, as.integer(geracoes$ID_ML_FEATURE_GENERATION[i]))
    mapaDefinitivo <- c(mapaDefinitivo, as.integer(idDefinitivo[1L]))
  }
  # Mapa em SQL e expressao de troca do identificador da geracao
  mapaGeracao <- paste0("(VALUES ", paste0("(", mapaProvisorio, ", ", mapaDefinitivo, ")", collapse = ", "), ") AS MAPA(PROVISORIO, DEFINITIVO)")
  trocaGeracao <- "COALESCE(MAPA.DEFINITIVO, x.ID_ML_FEATURE_GENERATION) AS ID_ML_FEATURE_GENERATION"

  ## Modelo preditivo
  # Insere o registro com a geracao convertida e obtem o identificador da sequence
  idModelo <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("
      INSERT INTO dk.ML_MODEL_REGISTRY BY NAME
      SELECT x.* EXCLUDE (ID_ML_MODEL_REGISTRY) REPLACE ({trocaGeracao})
      FROM im.ML_MODEL_REGISTRY x
      LEFT JOIN {mapaGeracao} ON MAPA.PROVISORIO = x.ID_ML_FEATURE_GENERATION
      WHERE x.ID_ML_MODEL_REGISTRY = 0
      RETURNING ID_ML_MODEL_REGISTRY
    ")
  )$ID_ML_MODEL_REGISTRY
  trocaModelo <- glue::glue("{as.integer(idModelo[1L])} AS ID_ML_MODEL_REGISTRY")

  ## Tabelas dependentes
  # Lineage e feature store somente das geracoes novas da execucao
  for(tabela in c("ML_FEATURE_LINEAGE", "ML_FEATURE_STORE")){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("
        INSERT INTO dk.{tabela} BY NAME
        SELECT x.* REPLACE ({trocaGeracao})
        FROM im.{tabela} x
        JOIN {mapaGeracao} ON MAPA.PROVISORIO = x.ID_ML_FEATURE_GENERATION
      ")
    )
  }
  # Target e predicoes, com a troca da geracao e do modelo
  for(tabela in c("ML_MODEL_TARGET", "ML_MODEL_PREDICTION")){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("
        INSERT INTO dk.{tabela} BY NAME
        SELECT x.* REPLACE ({trocaGeracao}, {trocaModelo})
        FROM im.{tabela} x
        LEFT JOIN {mapaGeracao} ON MAPA.PROVISORIO = x.ID_ML_FEATURE_GENERATION
      ")
    )
  }
  # Artefatos, com a troca do modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("INSERT INTO dk.ML_MODEL_ARTIFACT BY NAME SELECT * REPLACE ({trocaModelo}) FROM im.ML_MODEL_ARTIFACT")
  )

  ## Confirmacao da transacao
  # Grava as alteracoes em d
  DBI::dbCommit(DuckdbConnection())
  transacaoConfirmada <- TRUE

  ## Retorno
  # Retorna os identificadores definitivos
  return(list(
    modelRegistry = as.integer(idModelo[1L]),
    featureGeneration = unique(mapaDefinitivo[-1L])
  ))
}
####
## Fim
#

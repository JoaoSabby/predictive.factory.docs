#' @title Disponibilizar os Resultados da Execução no Banco Nativo do DuckDB
#'
#' @usage
#' DeployDuckdb()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Copia para o banco nativo do DuckDB (`dk`) as linhas das tabelas `ML_*` publicadas no
#' banco em memória (`im`) durante a execução, já com os identificadores definitivos.
#'
#' @details
#' É chamada por `RunPipeline()` depois de `AssignIdentifiers_ML_IM()` e antes de
#' `DeployOracle()`. As tabelas são copiadas na ordem das chaves estrangeiras, em uma
#' única transação de `dk`, por `INSERT INTO dk.<TABELA> BY NAME SELECT ... FROM
#' im.<TABELA>`, apenas com as linhas cujo identificador ainda não está em `dk`:
#'
#' | Tabela | Identificador verificado |
#' |:---|:---|
#' | `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE` | `ID_ML_FEATURE_GENERATION` |
#' | `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT`, `ML_MODEL_PREDICTION` | `ID_ML_MODEL_REGISTRY` |
#'
#' A verificação torna a cópia idempotente: uma geração de features reaproveitada de
#' execução anterior não é duplicada, e a retomada após uma falha não repete linhas.
#'
#' Antes da cópia, a lineage e a feature store de cada geração presente em `im` são
#' removidas de `dk`. Uma geração só é recalculada quando o Oracle ainda não a tem
#' (`CheckFeatureGenerationExists()`); se uma execução anterior a gravou em `dk` e falhou
#' antes do Oracle, as features recalculadas substituem as de `dk`, e os dois destinos
#' ficam com o mesmo snapshot. Gerações apenas reaproveitadas não têm linhas em `im` e
#' não são alteradas. Em caso de erro, a transação é desfeita e as tabelas de `im` são
#' preservadas.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DeployDuckdb, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeployDuckdb_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeployDuckdb, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeployDuckdb_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; substitui,
#' com `AssignIdentifiers_ML_IM()`, a `ConsolidateTables_ML()`.
#'
#' @section Efeitos Colaterais:
#' - substitui a lineage e a feature store das gerações recalculadas e insere linhas nas
#'   tabelas `ML_*` de `dk`.
#'
#' @returns Vetor inteiro nomeado, invisível, com o número de linhas inseridas por tabela.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployOracle}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. INSERT Statement: INSERT INTO ... BY NAME.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' DuckDB Foundation. Transaction Management.
#' \url{https://duckdb.org/docs/sql/statements/transactions}
#'
#' @examples
#' \dontrun{
#' DeployDuckdb()
#' }
#'
#' @importFrom DBI dbExecute dbBegin dbCommit dbRollback
#' @importFrom glue glue
#' @importFrom purrr imap_int walk
#'
#' @export
DeployDuckdb <- function(){
  ## Tabelas e identificadores verificados
  # Ordem das chaves estrangeiras
  tabelas <- c(
    ML_FEATURE_GENERATION = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_LINEAGE = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_STORE = "ID_ML_FEATURE_GENERATION",
    ML_MODEL_REGISTRY = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_TARGET = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_ARTIFACT = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_PREDICTION = "ID_ML_MODEL_REGISTRY"
  )

  ## Abertura da transacao em dk
  # Desfaz tudo em caso de erro
  DBI::dbBegin(DuckdbConnection())
  transacaoConfirmada <- FALSE
  on.exit(if(!transacaoConfirmada) DBI::dbRollback(DuckdbConnection()), add = TRUE)

  ## Substituicao das features regeneradas
  # Lineage e feature store de geracoes presentes em im substituem as linhas de dk
  purrr::walk(
    .x = c("ML_FEATURE_LINEAGE", "ML_FEATURE_STORE"),
    .f = function(tabela){
      DBI::dbExecute(
        conn = DuckdbConnection(),
        statement = glue::glue("
          DELETE FROM dk.{tabela}
          WHERE ID_ML_FEATURE_GENERATION IN (SELECT DISTINCT ID_ML_FEATURE_GENERATION FROM im.{tabela})
        ")
      )
    }
  )

  ## Copia de im para dk
  # Somente as linhas cujo identificador ainda nao esta em dk
  linhas <- purrr::imap_int(
    .x = tabelas,
    .f = function(chave, tabela){
      as.integer(DBI::dbExecute(
        conn = DuckdbConnection(),
        statement = glue::glue("
          INSERT INTO dk.{tabela} BY NAME
          SELECT x.* FROM im.{tabela} x
          WHERE NOT EXISTS (SELECT 1 FROM dk.{tabela} y WHERE y.{chave} = x.{chave})
        ")
      ))
    }
  )

  ## Confirmacao da transacao
  # Grava as alteracoes em dk
  DBI::dbCommit(DuckdbConnection())
  transacaoConfirmada <- TRUE

  ## Retorno
  # Linhas inseridas por tabela
  return(invisible(linhas))
}
####
## Fim
#

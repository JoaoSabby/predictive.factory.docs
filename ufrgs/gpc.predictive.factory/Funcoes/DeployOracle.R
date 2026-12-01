#' @title Disponibilizar os Resultados da Execução no Oracle Database
#'
#' @usage
#' DeployOracle()
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Copia para o Oracle Database, pelo catálogo `ora_bulk` (extensão `oraduck`, carga em
#' lote), as linhas das tabelas `ML_*` publicadas no banco em memória (`im`) durante a
#' execução, já com os identificadores definitivos.
#'
#' @details
#' Deploy, no projeto, é tornar os resultados disponíveis aos usuários do Oracle. É
#' chamada por `RunPipeline()` depois de `DeployDuckdb()`, com a mesma origem (`im`). As
#' tabelas são copiadas na ordem das chaves estrangeiras; para cada identificador
#' presente em `im` (geração de features ou modelo), a existência é verificada no Oracle
#' pelo catálogo `ora`, com o identificador como bind variable, e a cópia
#' (`INSERT INTO ora_bulk.<TABELA> BY NAME SELECT ... FROM im.<TABELA>`) ocorre apenas
#' quando o Oracle ainda não tem linhas daquele identificador:
#'
#' | Tabela | Identificador verificado |
#' |:---|:---|
#' | `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE` | `ID_ML_FEATURE_GENERATION` |
#' | `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT`, `ML_MODEL_PREDICTION` | `ID_ML_MODEL_REGISTRY` |
#'
#' A verificação por identificador, com o filtro levado ao Oracle, evita varrer as
#' tabelas grandes e torna a cópia idempotente: a retomada após uma falha copia apenas
#' o que faltou.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(DeployOracle, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeployOracle_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeployOracle, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeployOracle_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio experimental; substitui
#' `Deploy_ORACLE()`.
#'
#' @section Efeitos Colaterais:
#' - insere linhas nas tabelas `ML_*` do Oracle Database.
#'
#' @returns Vetor de caracteres, invisível, com as tabelas que receberam linhas.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployDuckdb}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. INSERT Statement: INSERT INTO ... BY NAME.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' Oracle. Oracle Database Administrator's Guide 19c: Loading Tables (direct-path
#' INSERT).
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/admin/managing-tables.html}
#'
#' @examples
#' \dontrun{
#' DeployOracle()
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom glue glue
#' @importFrom purrr imap map_lgl
#'
#' @export
DeployOracle <- function(){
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

  ## Copia de im para o Oracle
  # Por tabela e por identificador, somente o que o Oracle ainda nao tem
  copiadas <- purrr::imap(
    .x = tabelas,
    .f = function(chave, tabela){
      # Identificadores da execucao presentes em im
      ids <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = glue::glue("SELECT DISTINCT {chave} AS ID FROM im.{tabela}")
      )$ID
      # Copia cada identificador ausente no Oracle
      copiado <- purrr::map_lgl(
        .x = ids,
        .f = function(id){
          existeOracle <- DBI::dbGetQuery(
            conn = DuckdbConnection(),
            statement = glue::glue("SELECT COUNT(*) > 0 AS EXISTE FROM (SELECT 1 FROM ora.{tabela} WHERE {chave} = ? LIMIT 1)"),
            params = list(as.integer(id))
          )$EXISTE
          if(isTRUE(existeOracle)){
            return(FALSE)
          }
          DBI::dbExecute(
            conn = DuckdbConnection(),
            statement = glue::glue("INSERT INTO ora_bulk.{tabela} BY NAME SELECT * FROM im.{tabela} WHERE {chave} = ?"),
            params = list(as.integer(id))
          )
          TRUE
        }
      )
      any(copiado)
    }
  )

  ## Retorno
  # Tabelas que receberam linhas
  return(invisible(names(tabelas)[unlist(copiadas)]))
}
####
## Fim
#

#' @title Copiar as Tabelas de Biblioteca do Oracle para o DuckDB
#'
#' @usage
#' Publish_ML_LIBRARY(publishTables)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Copia para o DuckDB os registros de `ML_LIBRARY_METHOD` e `ML_LIBRARY_ARTIFACT`, carregados
#' no Oracle Database na criação das tabelas. Os registros já existentes no DuckDB não são
#' alterados.
#'
#' @details
#' As duas tabelas de biblioteca descrevem os métodos e os tipos de artefato, com seus
#' contratos JSON. Elas são carregadas uma única vez no Oracle; no DuckDB, a função insere
#' apenas os identificadores que ainda não existem, de modo que pode ser executada em toda
#' execução do pipeline. A leitura usa o catálogo `O`, anexado ao DuckDB por
#' `DuckdbConnection()`, e a gravação usa o catálogo `Q`, do serviço Quack.
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(Publish_ML_LIBRARY, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_LIBRARY_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_LIBRARY, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_LIBRARY_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - insere registros em `ML_LIBRARY_METHOD` e `ML_LIBRARY_ARTIFACT` no DuckDB.
#'
#' @param publishTables Vetor com os nomes das tabelas criadas no DuckDB pelo node
#'   `publishTables`. Usado apenas como dependência do pipeline.
#'
#' @returns Vetor de caracteres com os nomes das tabelas de biblioteca, invisível.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{DuckdbCreateTableFromOracle}}, \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' DuckDB. *INSERT Statement*.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' @examples
#' \dontrun{
#' # Pre-condicao: tabelas criadas no DuckDB
#' Publish_ML_LIBRARY(publishTables = publishTables)
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
Publish_ML_LIBRARY <- function(publishTables){

  ## Copia das tabelas de biblioteca
  # Tabelas e suas chaves
  tabelasBiblioteca <- c(
    ML_LIBRARY_METHOD = "ID_ML_LIBRARY_METHOD",
    ML_LIBRARY_ARTIFACT = "ID_ML_LIBRARY_ARTIFACT"
  )

  # Insere apenas os identificadores ausentes no DuckDB
  for(tabela in names(tabelasBiblioteca)){
    chave <- tabelasBiblioteca[[tabela]]
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("
        INSERT INTO Q.{tabela} BY NAME
        SELECT * FROM O.{tabela} AS ORIGEM
        WHERE ORIGEM.{chave} NOT IN (SELECT {chave} FROM Q.{tabela})
      ")
    )
  }

  ## Retorno
  # Retorna os nomes das tabelas
  return(invisible(names(tabelasBiblioteca)))
}
####
## Fim
#

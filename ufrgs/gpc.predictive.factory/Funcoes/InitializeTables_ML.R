#' @title Inicializar as Tabelas ML_* nos Catálogos DuckDB
#'
#' @usage
#' InitializeTables_ML(
#'   pipelineBegin,
#'   tabelasML = c(
#'     "ML_LIBRARY_METHOD", "ML_LIBRARY_ARTIFACT", "ML_FEATURE_GENERATION",
#'     "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE", "ML_MODEL_REGISTRY",
#'     "ML_MODEL_TARGET", "ML_MODEL_ARTIFACT", "ML_MODEL_PREDICTION"
#'   ),
#'   tabelasBiblioteca = c("ML_LIBRARY_METHOD", "ML_LIBRARY_ARTIFACT")
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Prepara os catálogos DuckDB usados na execução: cria no DuckDB nativo (`dk`) as
#' tabelas `ML_*` ausentes, carrega nelas o histórico do Oracle Database (`ora`),
#' sincroniza as tabelas de biblioteca e cria, no DuckDB em memória (`im`), as
#' tabelas vazias que recebem as publicações da execução corrente.
#'
#' @details
#' A função é o comando do node `tablesInitialized`, executado logo após
#' `pipelineBegin`. As etapas são:
#'
#' 1. Lista as tabelas já existentes no catálogo `dk` por `duckdb_tables()`.
#' 1. Para cada tabela de `tabelasML` ausente em `dk`, na ordem informada (que
#'     respeita as chaves estrangeiras):
#'     - calcula `sequence_start` como o maior identificador publicado no Oracle
#'         mais um, apenas para `ML_FEATURE_GENERATION` e `ML_MODEL_REGISTRY`, que
#'         possuem sequence;
#'     - renderiza o template `ddl_duckdb_<TABELA>.sql` com `catalog = "d"` e
#'         executa o DDL, que cria a sequence e a tabela com as restrições do Oracle;
#'     - copia o histórico com `INSERT INTO dk.<TABELA> BY NAME SELECT * FROM ora.<TABELA>`.
#' 1. Para as tabelas de biblioteca, insere em `dk` os identificadores presentes no
#'     Oracle e ausentes no DuckDB, de modo que novos métodos e novos tipos de
#'     artefato cadastrados no Oracle fiquem disponíveis sem recriar o espelho.
#' 1. Para cada tabela transacional (todas exceto as de biblioteca), cria a tabela em
#'     `im` com a estrutura de `dk` e sem linhas, quando ainda não existe
#'     (`CREATE TABLE IF NOT EXISTS im.<TABELA> AS SELECT * FROM dk.<TABELA> LIMIT 0`).
#'     As tabelas existentes são preservadas: ao retomar uma execução interrompida, os
#'     nodes já concluídos não são refeitos pelo `targets`, e as linhas que eles
#'     publicaram precisam continuar em `im`. A limpeza de `im` entre execuções de modelos
#'     diferentes é feita antes do `tar_make()`, por `CheckExecutionContext_IM()`.
#'
#' 1. Recria em `dk` a view `VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`, lida
#'     por `TuneModelInitialGrid()`, a partir do template de mesmo nome. A view existe desde
#'     a primeira execução; sem histórico de tuning, ela apenas não devolve linhas.
#'
#' As tabelas de `im` não possuem chaves nem valores padrão: recebem identificadores
#' provisórios, não positivos, que `ConsolidateTables_ML()` troca pelos
#' identificadores definitivos de `dk`.
#'
#' A sequence é criada uma única vez, na criação da tabela em `dk`. Como as linhas
#' do histórico são inseridas com o identificador do Oracle, a sequence não avança
#' nessa carga; por isso inicia no maior identificador mais um.
#'
#' ::: {.callout-note}
#' **Lacunas na numeração:** a sequence do DuckDB avança mesmo quando a inserção
#' falha. Uma falha entre `nextval()` e a confirmação da transação deixa uma lacuna
#' no identificador, sem efeito sobre a integridade referencial.
#' :::
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(InitializeTables_ML, prefix = "##", code = FALSE,
#'   narrow = TRUE), "InitializeTables_ML_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(InitializeTables_ML, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "InitializeTables_ML_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio experimental: a interface
#' pode mudar entre versões 0.x sem garantia de compatibilidade.
#'
#' @section Efeitos Colaterais:
#' - cria sequences e tabelas no catálogo `dk` quando ausentes;
#' - insere em `dk` o histórico do Oracle e os novos registros de biblioteca;
#' - cria as tabelas transacionais ausentes no catálogo `im`;
#' - recria a view do histórico de tuning no catálogo `dk`.
#'
#' @param pipelineBegin Objeto devolvido pelo node `pipelineBegin`. Não é usado no
#'   corpo da função: estabelece a dependência no grafo do `targets`.
#' @param tabelasML Vetor de caracteres com os nomes das tabelas `ML_*`, em ordem
#'   compatível com as chaves estrangeiras.
#' @param tabelasBiblioteca Vetor de caracteres com as tabelas de biblioteca,
#'   sincronizadas a cada execução e não recriadas em `im`.
#'
#' @returns Vetor de caracteres, invisível, com os nomes das tabelas criadas em `im`.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{ConsolidateTables_ML}}, \code{\link{Deploy_ORACLE}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{CheckExecutionContext_IM}},
#'   \code{\link{TemplateRender}}
#'
#' @references
#' DuckDB. ATTACH and DETACH Statements.
#' \url{https://duckdb.org/docs/sql/statements/attach}
#'
#' DuckDB. CREATE SEQUENCE Statement.
#' \url{https://duckdb.org/docs/sql/statements/create_sequence}
#'
#' DuckDB. In-Memory Databases.
#' \url{https://duckdb.org/docs/connect/overview#in-memory-database}
#'
#' @examples
#' \dontrun{
#' InitializeTables_ML(pipelineBegin = pipelineBegin)
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom glue glue
#'
#' @export
InitializeTables_ML <- function(
    pipelineBegin,
    tabelasML = c(
      "ML_LIBRARY_METHOD", "ML_LIBRARY_ARTIFACT", "ML_FEATURE_GENERATION",
      "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE", "ML_MODEL_REGISTRY",
      "ML_MODEL_TARGET", "ML_MODEL_ARTIFACT", "ML_MODEL_PREDICTION"
    ),
    tabelasBiblioteca = c("ML_LIBRARY_METHOD", "ML_LIBRARY_ARTIFACT")
){
  ## Tabelas existentes no DuckDB nativo
  # Consulta o catalogo dk
  tabelasExistentes <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT table_name FROM duckdb_tables() WHERE database_name = 'dk'"
  )$table_name
  # Tabelas que possuem sequence no identificador
  tabelasSequencia <- c("ML_FEATURE_GENERATION", "ML_MODEL_REGISTRY")

  ## Criacao e carga do historico no catalogo dk
  # Percorre as tabelas na ordem das chaves estrangeiras
  for(tabela in setdiff(tabelasML, tabelasExistentes)){
    # Primeiro identificador da sequence, apos o maior ID publicado no Oracle
    inicioSequencia <- 1L
    if(tabela %in% tabelasSequencia){
      inicioSequencia <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = glue::glue("SELECT COALESCE(MAX(ID_{tabela}), 0) + 1 AS N FROM ora.{tabela}")
      )$N
    }
    # Executa o DDL renderizado do template
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = TemplateRender(
        fileTemplate = glue::glue("ddl_duckdb_{tabela}.sql"),
        tagsTemplate = list(catalog = "dk", sequence_start = as.integer(inicioSequencia))
      )
    )
    # Copia o historico publicado no Oracle
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("INSERT INTO dk.{tabela} BY NAME SELECT * FROM ora.{tabela}")
    )
  }

  ## Sincronizacao das tabelas de biblioteca
  # Insere apenas os identificadores ausentes no DuckDB nativo
  for(tabela in tabelasBiblioteca){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("
        INSERT INTO dk.{tabela} BY NAME
        SELECT * FROM ora.{tabela} AS ORIGEM
        WHERE ORIGEM.ID_{tabela} NOT IN (SELECT ID_{tabela} FROM dk.{tabela})
      ")
    )
  }

  ## Criacao das tabelas da execucao no catalogo im
  # Estrutura de d, sem linhas e sem restricoes; preserva as tabelas existentes
  tabelasIm <- setdiff(tabelasML, tabelasBiblioteca)
  for(tabela in tabelasIm){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("CREATE TABLE IF NOT EXISTS im.{tabela} AS SELECT * FROM dk.{tabela} LIMIT 0")
    )
  }

  ## View do historico de tuning
  # Lida por TuneModelInitialGrid; recriada a cada execucao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = TemplateRender(
      fileTemplate = "ddl_duckdb_VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC.sql",
      tagsTemplate = list(catalog = "dk")
    )
  )

  ## Retorno
  # Retorna os nomes das tabelas criadas em im
  return(invisible(tabelasIm))
}
####
## Fim
#

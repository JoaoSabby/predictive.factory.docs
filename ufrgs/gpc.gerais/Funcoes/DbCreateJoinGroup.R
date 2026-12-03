#' @title Criação de Join Group In-Memory no Banco de Dados Oracle
#'
#' @usage DbCreateJoinGroup(tableName, tablesJoin, keyJoin)
#'
#' @description
#' Função destinada à criação de um Join Group na arquitetura In-Memory do Oracle
#' Database. Esta estrutura otimiza a execução de consultas baseadas em junções de
#' tabelas ao armazenar arrays de dicionários de compressão comuns em memória.
#'
#' @details
#' A criação de Join Groups otimiza operações de junção ao compartilhar dicionários
#' globais para as colunas especificadas. As operações de junção, representadas na
#' álgebra relacional como $A \bowtie B$, tornam-se computacionalmente eficientes,
#' minimizando o uso de CPU no desdobramento de dicionários durante os algoritmos de
#' *hash joins* executados pelo otimizador de banco de dados. A complexidade do hash 
#' join aproxima-se de $\mathcal{O}(N)$.
#'
#' O comando gerado segue a sintaxe estruturada (DDL) do Oracle:
#' \code{CREATE INMEMORY JOIN GROUP nome (tab_1(coluna), tab_2(coluna));}
#'
#' É imperativo que a função externa \code{ConexaoDb()} já esteja disponível no
#' escopo global para prover o objeto de conexão da biblioteca \pkg{DBI} integrada
#' nativamente ao driver \pkg{ROracle}.
#'
#' @param tableName \code{character}. Nome do Join Group a ser criado no esquema.
#' @param tablesJoin \code{character}. Vetor de strings contendo os nomes das
#' tabelas físicas que farão parte do agrupamento In-Memory.
#' @param keyJoin \code{character}. Nome da coluna chave utilizada para realizar a
#' junção comum entre as tabelas parametrizadas.
#'
#' @return Retorna de forma invisível o resultado da execução nativa da função
#' \code{dbExecute}, que representa a quantidade de linhas afetadas (0 para DDL).
#'
#' @seealso \code{\link[DBI]{dbExecute}}, \code{\link[glue]{glue}}
#'
#' @references
#' Oracle Corporation. Oracle Database In-Memory Guide, 21c. Seção: In-Memory Join
#' Groups. Disponível em: https://docs.oracle.com/en/database/oracle/oracle-database
#'
#' @examples
#' \dontrun{
#' # Definicao dos parametros exigidos para a criacao do Join Group
#' nomeGrupo <- "JG_SEQUENCIA_CLIENTE"
#' tabelas <- c("TABELA_01", "TABELA_02", "TABELA_03")
#' chave <- "SEQUENCIA_CLIENTE"
#'
#' # Execucao da funcao geradora
#' DbCreateJoinGroup(
#'   tableName = nomeGrupo,
#'   tablesJoin = tabelas,
#'   keyJoin = chave
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#' @importFrom purrr walk
#'
#' @export
DbCreateJoinGroup <- function(tableName, tablesJoin, keyJoin){
  
  # Elimina join group se existir
  try(DBI::dbExecute(ConexaoDB(), glue::glue("DROP INMEMORY JOIN GROUP {tableName}")), silent = TRUE)
  
  # Formata a string de cada elemento do vetor com a respectiva coluna de join
  # Consolida os elementos textuais separados por virgula e quebra de linha
  consolidatedElements <- paste0("   ", tablesJoin, "(", keyJoin, ")", collapse = ",\n")
  
  # Constroi a query DDL utilizando a funcao glue para aplicar a identacao
  query <- glue::glue(
    "CREATE INMEMORY JOIN GROUP {tableName} (\n",
    "{consolidatedElements}\n",
    ")"
  )
  
  # Executa a query montada diretamente no banco de dados via submissao DBI
  tryCatch(
    expr =  dbExecute(
      conn = ConexaoDB(), 
      statement = query
    ), 
    error = function(e) {
      stop(glue("ERRO FATAL em INMEMORY JOIN GROUP {tableName}\n{query}\n\n{e$message}"))
    }
  )  
  
  dbExecute(ConexaoDB(), "COMMIT")
  
  # Dispara a transferencia dos blocos do armazenamento fisico para a memoria
  purrr::walk(tablesJoin, function(tableJoin){
    
    # Monta query para forcar populacao
    query <- glue::glue("
      BEGIN
        DBMS_INMEMORY.REPOPULATE(
          SCHEMA_NAME => 'BDQ',
          TABLE_NAME  => '{tableJoin}',
          FORCE       => TRUE
        );
      END;
    ")
    
    # O motor consolidara os dois objetos simultaneamente no dicionario comum
    tryCatch(
      expr =  dbExecute(
        conn = ConexaoDB(), 
        statement = query
      ), 
      error = function(e) {
        stop(glue::glue("ERRO FATAL ao popular INMEMORY {tableJoin}\n{query}\n\n{e$message}"))
      }
    )
  })
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 

#' Motor central para gerar as instrucoes SQL de CAST (Uso Interno)
#'
#' @param tipo Tipo do dado ("integer", "double", "float", "logical", "character", "date")
#' @param expressaoAlvo Nome da coluna ou valor (ex: '"Cli"', '1') Se NULL, retorna metadados
#' @param tamanho Quantidade de digitos ou caracteres
#' @param decimais Casas decimais (apenas para double)
#'
#' @details
#' Explicacao para o tipo = "float" (BINARY_FLOAT)
#' Delega os calculos diretamente ao hardware do servidor
#' Garante desempenho imensamente superior ao tipo NUMBER padrao do Oracle para  
#' variaveis continuas de Machine Learning e operacoes estatisticas onde fracoes exatas nao importam 
#' Proibido para dados financeiros faturas saldos chaves primarias e IDs
#' Por operar em base binaria ele nao representa decimais exatos
#'
#' @return Metadados em lista (para DbCast) ou instrucao dbplyr::sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Gerando metadados (quando expressaoAlvo e omitida)
#' DbCastSQL(
#'   tipo = "integer",
#'   tamanho = 9
#' )
#' 
#' # Gerando instrucao SQL pronta
#' DbCastSQL(
#'   tipo = "integer",
#'   expressaoAlvo = '"Cli"',
#'   tamanho = 9
#' )
#' } 
DbCastSQL <- function(tipo, expressaoAlvo = NULL, tamanho = NULL, decimais = NULL){
  
  # Verifica se o tipo exige tamanho e se ele foi omitido
  if(tipo %in% c("integer", "character") && is.null(tamanho)){
    
    # Interrompe a execucao avisando a falta do tamanho
    stop(glue("ERRO: O tipo \"{tipo}\" precisa do \"tamanho\""))
  }
  
  # Verifica se o tipo e double e se falta tamanho ou decimais
  if(tipo == "double" && (is.null(tamanho) || is.null(decimais))){
    
    # Interrompe a execucao avisando a falta de parametros numericos
    stop(glue("ERRO: O tipo \"double\" precisa de \"tamanho\" e \"decimais\""))
  }
  
  # Verifica se a expressao alvo nao foi fornecida (modo de uso dentro do DbCast)
  if(is.null(expressaoAlvo)){
    
    # Cria uma lista de metadados e armazena no objeto "metadadosCast"
    metadadosCast <- list(
      tipo = tipo, 
      tamanho = tamanho, 
      decimais = decimais
    )
    
    # Retorno da funcao no modo metadados
    return(metadadosCast)
  }
  
  # Avalia se o tipo de dado solicitado pelo usuário e um número inteiro
  if(tipo == "integer"){
    
    # Monta a instrucao SQL para conversao fisica em número sem casas decimais e guarda na variável "comandoSQL"
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER({tamanho}, 0))")
    
    # Avalia se o tipo solicitado e um número decimal de precisao fixa
  } else if(tipo == "double"){
    
    # Monta a instrucao SQL cravando o tamanho total e a quantidade de casas decimais esperadas
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER({tamanho}, {decimais}))")
    
    # Avalia se o tipo solicitado e um número de ponto flutuante binário
  } else if(tipo == "float"){
    
    # Monta a instrucao SQL convertendo para o tipo nativo de alta performance do Oracle (BINARY_FLOAT)
    comandoSQL <- glue("CAST({expressaoAlvo} AS BINARY_FLOAT)")
    
    # Avalia se o tipo solicitado e uma string ou texto categorico
  } else if(tipo == "character"){
    
    # Monta a instrucao SQL limitando o campo ao tamanho máximo de caracteres estipulado (VARCHAR2)
    comandoSQL <- glue("CAST({expressaoAlvo} AS VARCHAR2({tamanho}))")
    
    # Avalia se o tipo solicitado e estritamente uma data
  } else if(tipo == "date"){
    
    # Monta a instrucao SQL formatando o valor como uma data pura no banco de dados
    comandoSQL <- glue("TO_DATE({expressaoAlvo}, 'YYYY-MM-DD')")
    
    # Avalia se o tipo solicitado e um valor logico/booleano (TRUE/FALSE)
  } else if(tipo == "logical"){
    
    # Monta a instrucao SQL usando o padrao Oracle de um único digito numerico para máxima otimizacao de memoria RAM
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER(1, 0))")
    
    # Captura qualquer outro tipo de dado que nao tenha sido explicitamente mapeado nas regras acima
  } else {
    
    # Interrompe a execucao do script imediatamente e exibe no console o erro contendo o tipo nao reconhecido
    stop(glue("ERRO: O tipo \"{tipo}\" nao e reconhecido"))
  }
  
  # Transforma a string de texto puro em um objeto formal reconhecido pelo motor de traducao do banco de dados
  querySQL <- sql(comandoSQL)
  
  # Retorno da funcao no modo instrucao SQL
  return(querySQL)
}
####
## Fim
#
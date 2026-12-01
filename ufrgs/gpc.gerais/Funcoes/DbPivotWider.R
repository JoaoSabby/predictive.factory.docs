#' Pivotar dados In-Memory (Transformar linhas em colunas via CASE WHEN)
#'
#' @param .data O objeto do dbplyr (tbl) 
#' @param names_from Coluna que contem as categorias que virarao colunas
#' @param values_from Coluna que contem os valores a serem preenchidos
#' @param valores Vetor com categorias unicas (se NULL busca no banco automaticamente)
#' @param names_prefix Prefixo para nomear as colunas
#' @param names_sep Separador para unir o nome da coluna com a categoria
#' @param values_fn Funcao R em string para agregar os dados (padrao "max")
#' @param values_fill Valor padrao para preencher os casos onde a categoria nao existe no grupo
#'
#' @return Objeto dbplyr contendo a base sumarizada e pivotada mantendo as chaves originais
#'
#' @examples
#' \dontrun{
#' # Uso padrao que gerara colunas limpas (ex: "Consulta", "Financeiro")
#' query |>
#'   DbPivotWider(
#'     names_from = VfpQtdDigital,
#'     values_from = Qtd,
#'     values_fill = 0
#'   )
#' 
#' # Uso com names_sep que gerara colunas compostas (ex: "VfpQtdDigital_Consulta")
#' query |>
#'   DbPivotWider(
#'     names_from = VfpQtdDigital,
#'     values_from = Qtd,
#'     names_sep = "_",
#'     values_fill = 0
#'   )
#' }
DbPivotWider <- function(.data, names_from, values_from, valores = NULL, names_prefix = NULL, names_sep = NULL, values_fn = "max", values_fill = NULL){
  
  # Captura os nomes como texto garantindo suporte tanto para aspas quanto sem aspas
  nomeNamesFrom <- as.character(substitute(names_from))
  nomeValuesFrom <- as.character(substitute(values_from))
  
  # Converte para simbolos puros para evitar injecao de texto literal no SQL
  simboloNamesFrom <- as.name(nomeNamesFrom)
  simboloValuesFrom <- as.name(nomeValuesFrom)
  simboloAgregador <- as.name(values_fn)
  
  # Verifica se os valores nao foram fornecidos para realizar a busca automatica
  if(is.null(valores)){
    
    # Executa a query injetando o simbolo para suportar chamadas com aspas no select/filter
    valores <- .data |>
      ungroup() |>
      select(
        !!simboloNamesFrom
      ) |>
      filter(
        !is.na(!!simboloNamesFrom)
      ) |>
      distinct() |>
      pull()
  }
  
  # Cria a lista vazia para armazenar as instrucoes analiticas sem aninhamento
  expressoesSummarise <- list()
  
  # Itera sobre cada categoria mapeada valida para construir a agregacao condicional
  for(valorAtual in valores){
    
    # Tratamento da nomenclatura da nova coluna respeitando a hierarquia do tidyr
    if(!is.null(names_prefix)){
      
      # Prioridade 1: Utiliza o prefixo explicito informado pelo usuario
      nomeVariavelSQL <- str_c(names_prefix, valorAtual)
      
    } else if(!is.null(names_sep)){
      
      # Prioridade 2: Une o nome da coluna original ao valor utilizando o separador
      nomeVariavelSQL <- str_c(nomeNamesFrom, names_sep, valorAtual)
    } else {
      
      # Prioridade 3: Comportamento padrao tidyr deixando o nome da categoria limpo
      nomeVariavelSQL <- as.character(valorAtual)
    }
    
    # Verifica se o usuario solicitou preenchimento de nulos para envelopar a agregacao
    if(is.null(values_fill)){
      
      # Monta a expressao avaliando o agregador dinamico e o condicional puro
      expressoesSummarise[[nomeVariavelSQL]] <- bquote(
        .(simboloAgregador)(
          ifelse(
            test = .(simboloNamesFrom) == .(valorAtual),
            yes = .(simboloValuesFrom),
            no = NA
          ),
          na.rm = TRUE
        )
      )
      
    } else {
      
      # Envelopa a expressao com coalesce para garantir a substituicao nativa no SQL
      expressoesSummarise[[nomeVariavelSQL]] <- bquote(
        coalesce(
          .(simboloAgregador)(
            ifelse(
              test = .(simboloNamesFrom) == .(valorAtual),
              yes = .(simboloValuesFrom),
              no = NA
            ),
            na.rm = TRUE
          ),
          .(values_fill)
        )
      )
    }
  }
  
  # Captura todas as colunas existentes na tabela atual
  colunasAtuais <- colnames(.data)
  
  # Subtrai as colunas de nome e valor para descobrir quem sao as chaves de agrupamento
  colunasChave <- setdiff(
    x = colunasAtuais, 
    y = c(nomeNamesFrom, nomeValuesFrom)
  )
  
  # Transforma o vetor de nomes de colunas em uma lista de simbolos
  simbolosChave <- lapply(
    X = colunasChave, 
    FUN = as.name
  )
  
  # Aplica o agrupamento automatico pelas chaves e em seguida sumariza e pivota
  queryModificada <- .data |>
    group_by(
      !!!simbolosChave
    ) |>
    summarise(
      !!!expressoesSummarise
    ) |> 
    ungroup()
  
  # Retorno da query blindada limpa e perfeitamente pivotada
  return(queryModificada)
}
####
## Fim
#

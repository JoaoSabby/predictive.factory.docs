#' @title Executar o Pipeline Preditivo de um Modelo Preditivo
#'
#' @usage
#' RunPipeline(
#'   targetModel,
#'   dataReferencia = DbDataMax(),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Ponto de entrada da Predictive Factory. Valida o nome do modelo preditivo, verifica se o
#' modelo preditivo já foi registrado para a combinação de parâmetros informada e, quando
#' ainda não existe, gera a configuração de execução, dispara o pipeline `targets` e, ao
#' final, consolida e disponibiliza os resultados no Oracle Database.
#'
#' @details
#' A identificação de uma execução é a combinação de `targetModel`, `dataReferencia`,
#' `predictionHorizon`, `summaryWindow` e `landmarkWindow`. A função segue as etapas:
#'
#' 1. converte `targetModel` para maiúsculas e valida o formato pela expressão regular
#'     `^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$`: apenas letras, números e underline, sem underline
#'     no início, no fim ou repetido;
#' 1. leva `dataReferencia` ao primeiro dia do mês (`lubridate::floor_date()`), para que
#'     a verificação, a configuração e a publicação usem a mesma chave;
#' 1. garante a execução exclusiva: se o arquivo `predictive_factory.lock` existe na pasta
#'     `gpc.predictive.factory`, outra learning task está em execução e a função é
#'     interrompida; caso contrário, cria o arquivo com o modelo, o PID e o início, e o
#'     remove ao final, com sucesso ou com erro;
#' 1. consulta `ML_MODEL_REGISTRY` no Oracle por meio de `CheckPredictiveModelExists()`;
#'     se o modelo existir, encerra sem reprocessar;
#' 1. cria pastas, datas e o arquivo YAML de configuração por meio de
#'     `ConfigurePredictiveModelRun()`;
#' 1. garante, por `CheckExecutionContext_IM()`, que o catálogo `im` pertence a este
#'     modelo: se pertence (retomada), preserva as publicações dos nodes já concluídos;
#'     caso contrário, limpa `im` e invalida o store, para que todos os nodes sejam
#'     refeitos;
#' 1. executa `targets::tar_make()` com o script `_targets.R` do orquestrador, o
#'     repositório do modelo como `store`, relatório `"balanced"` e workers `crew`; os
#'     nodes publicam seus resultados no DuckDB em memória (`im`);
#' 1. publica os artefatos de log da execução (`Publish_ML_MODEL_ARTIFACT_LOG()`);
#' 1. consolida `im` no DuckDB nativo (`dk`), com os identificadores definitivos
#'     (`ConsolidateTables_ML()`);
#' 1. disponibiliza o modelo no Oracle Database (`Deploy_ORACLE()`);
#' 1. remove as tabelas de `im` (`DropTables_ML_IM()`).
#'
#' As etapas posteriores ao `tar_make()` ficam fora do grafo do `targets` porque
#' dependem do store completo (metadados, progresso e telemetria de todos os nodes) e
#' porque a consolidação e o deploy devem ocorrer uma única vez, após o sucesso de todos
#' os nodes.
#'
#' ::: {.callout-tip}
#' **Falha no deploy:** o Oracle não executa as cópias em uma única transação; uma falha
#' depois da cópia de `ML_MODEL_REGISTRY` deixaria o modelo registrado sem todos os
#' resultados. Por isso, quando `CheckPredictiveModelExists()` encontra o modelo no Oracle,
#' `RunPipeline()` localiza o mesmo modelo em `dk` e chama `Deploy_ORACLE()`, que copia
#' apenas as tabelas ainda ausentes; com o deploy completo, nenhuma linha é copiada.
#' :::
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-database"></i> **Idempotência:**
#' Uma segunda chamada com os mesmos parâmetros não reprocessa o modelo: a existência do
#' registro em `ML_MODEL_REGISTRY` interrompe a execução antes da geração de dados.
#' :::
#'
#' @section Fluxo Lógico:
#' `r flow_embed(flow_view(RunPipeline, prefix = "##", code = FALSE,
#'   narrow = TRUE), "RunPipeline_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(RunPipeline, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "RunPipeline_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (etapas de
#' consolidação e deploy após o `tar_make()`), em estágio experimental.
#'
#' @section Efeitos Colaterais:
#' - registra `on.exit(TerminateNodeRun())`, que fecha todas as conexões de banco de dados
#'   ao final, inclusive em caso de erro;
#' - cria a estrutura de pastas e o arquivo `_PredictiveModelRunConfig.yaml` do modelo,
#'   por meio de `ConfigurePredictiveModelRun()`;
#' - define a variável de ambiente `GPC_PREDICTIVE_FACTORY_RUN_CONFIG` e o lock de
#'   execução do modelo;
#' - cria e, ao final, remove o arquivo `predictive_factory.lock` na pasta
#'   `gpc.predictive.factory`, que impede duas learning tasks ao mesmo tempo;
#' - executa o pipeline `targets`, que grava o repositório `_targets` e as tabelas `ML_*`
#'   de `im`;
#' - insere as tabelas `ML_*` em `dk` e no Oracle Database e remove as tabelas de `im`.
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o nome do alvo de predição
#'   (por exemplo, `"OF_INFLOW_AUTHORISED"`). É convertido para maiúsculas; a execução é
#'   interrompida com erro quando contém caracteres fora de letras, números e underline.
#' @param dataReferencia Data de referência da execução (`Date` ou texto no formato
#'   `"AAAA-MM-DD"`). O padrão `DbDataMax()` usa a data mais recente disponível no banco.
#'   É levada ao primeiro dia do mês.
#' @param predictionHorizon Inteiro com o número de meses à frente a serem previstos
#'   (padrão: `3L`).
#' @param summaryWindow Inteiro com o número de meses usados na sumarização dos
#'   preditores (padrão: `6L`).
#' @param landmarkWindow Inteiro com o número de meses de profundidade histórica dos
#'   preditores (padrão: `36L`).
#'
#' @returns Retorna invisivelmente `TRUE` quando o modelo já existia e, após a execução,
#'   o identificador definitivo do modelo (`ID_ML_MODEL_REGISTRY`). Erros do pipeline são
#'   propagados por `tar_make()`.
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{CheckPredictiveModelExists}},
#'   \code{\link{ConfigurePredictiveModelRun}}, \code{\link{TerminateNodeRun}},
#'   \code{\link{ConsolidateTables_ML}}, \code{\link{Deploy_ORACLE}},
#'   \code{\link[targets]{tar_make}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' The targets R Package User Manual.
#' \url{https://books.ropensci.org/targets/}
#'
#' crew: A Distributed Worker Launcher Framework.
#' \url{https://wlandau.github.io/crew/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: ambiente carregado por _Setup.R
#' RunPipeline(
#'   targetModel = "OF_INFLOW_AUTHORISED",
#'   dataReferencia = as.Date("2026-01-01"),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom targets tar_make
#' @importFrom lubridate floor_date
#'
#' @export
RunPipeline <- function(
    targetModel,
    dataReferencia = DbDataMax(),
    predictionHorizon = 3L,
    summaryWindow = 6L,
    landmarkWindow = 36L
){
  
  ## Registro da finalizacao de seguranca
  # Finalizacao de seguranca
  on.exit(TerminateNodeRun())
  
  ## Validacao do nome do modelo preditivo
  # Deixa em maiusculo
  targetModel <- toupper(targetModel)
  
  if(!grepl("^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$", targetModel)){
    stop("targetModel permite somente letras maiúsculas de A a Z, números e underline.")
  }

  ## Data de referencia no primeiro dia do mes
  # Mesma chave na verificacao, na configuracao e na publicacao
  dataReferencia <- lubridate::floor_date(as.Date(dataReferencia), unit = "month")

  ## Execucao exclusiva da Predictive Factory
  # Arquivo de lock comum a todas as learning tasks
  arquivoLock <- file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "predictive_factory.lock")
  # Interrompe se outra learning task estiver em execucao
  if(file.exists(arquivoLock)){
    stop(
      "Outra learning task esta em execucao:\n",
      paste(readLines(arquivoLock, warn = FALSE), collapse = "\n"),
      "\nSe nenhuma execucao estiver ativa, remova o arquivo ", arquivoLock,
      call. = FALSE
    )
  }
  # Registra o modelo, o processo e o inicio da execucao
  writeLines(
    text = c(
      paste("targetModel:", targetModel),
      paste("dataReferencia:", format(dataReferencia)),
      paste("pid:", Sys.getpid()),
      paste("inicio:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
    ),
    con = arquivoLock
  )
  # Libera o lock ao final, com sucesso ou com erro
  on.exit(unlink(arquivoLock), add = TRUE)
  
  ## Verificacao de modelo ja registrado
  # Verifica se o modelo preditivo esta disponivel
  existsPredictiveModel <- CheckPredictiveModelExists(
    targetModel = targetModel,
    dataReferencia = dataReferencia,
    predictionHorizon = predictionHorizon,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  # Se o modelo existe no Oracle
  if(existsPredictiveModel){
    # Completa um deploy interrompido: copia apenas as tabelas ausentes no Oracle
    idRegistro <- try(
      expr = DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = "
          SELECT r.ID_ML_MODEL_REGISTRY
          FROM dk.ML_MODEL_REGISTRY r
          JOIN dk.ML_FEATURE_GENERATION g USING (ID_ML_FEATURE_GENERATION)
          WHERE r.TARGET_MODEL = ? AND r.DATA_REFERENCIA = ? AND r.PREDICTION_HORIZON = ?
            AND g.SUMMARY_WINDOW = ? AND g.LANDMARK_WINDOW = ?
        ",
        params = list(
          targetModel, DataNoPrimeiroDia(dataReferencia), as.integer(predictionHorizon),
          as.integer(summaryWindow), as.integer(landmarkWindow)
        )
      )$ID_ML_MODEL_REGISTRY,
      silent = TRUE
    )
    if(!inherits(idRegistro, "try-error") && length(idRegistro) == 1L){
      Deploy_ORACLE(modelRegistry = idRegistro)
    }
    return(invisible(TRUE))
  }
  
  ## Geracao da configuracao de execucao
  # Definicao da configuracao de execucao
  modelRunConfig <- ConfigurePredictiveModelRun(
    targetModel = targetModel,
    dataReferencia = dataReferencia,
    predictionHorizon = predictionHorizon,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Contexto da execucao no DuckDB em memoria
  # Limpa im e invalida o store quando im nao pertence a este modelo
  CheckExecutionContext_IM(
    idModel = modelRunConfig$idModel,
    storePath = modelRunConfig$paths$modelPath
  )

  ## Execucao do pipeline targets
  # Executa pipeline
  tar_make(
    script = modelRunConfig$paths$scriptPath,
    store = modelRunConfig$paths$modelPath,
    reporter = "balanced",
    use_crew = TRUE
  )

  ## Publicacao apos o pipeline
  # Artefatos de log da execucao
  Publish_ML_MODEL_ARTIFACT_LOG(modelRunConfig = modelRunConfig)
  # Consolidacao de im em d com identificadores definitivos
  idsDefinitivos <- ConsolidateTables_ML()
  # Disponibilizacao no Oracle
  Deploy_ORACLE(modelRegistry = idsDefinitivos$modelRegistry)
  # Remocao das tabelas da execucao em memoria
  DropTables_ML_IM()

  ## Retorno
  # Retorna o identificador definitivo do modelo
  return(invisible(idsDefinitivos$modelRegistry))
}
####
## Fim
#

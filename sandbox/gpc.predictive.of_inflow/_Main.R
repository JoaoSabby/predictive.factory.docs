####
## Predicao do consentimento de Open Finance inflow (Concorrentes ==> Banrisul)
#

setwd(paste0(Sys.getenv("DirProjetos"), "/gpc.predictive.of_inflow/"))
library(targets)
options(basicPackages = TRUE)
source("../gpc.predictive.factory/_Setup.R")

# Funcoes da fabrica de modelos preditivos
SourceFuncoesProjeto("gpc.predictive.factory")

# Executa pipeline de predicaof
RunPipeline(
  targetModel = "OF_INFLOW_AUTHORISED", # Nome do alvo do modelo
  dataReferencia = "2026-09-01",        # Data de referencia para processamento
  predictionHorizon = 3L,              # Periodo a frente de predicao (predicao ate essa quantidade de meses)
  summaryWindow = 6L,                 # Quantidade de meses passados para agregacoes
  landmarkWindow = 36L                 # Quantidade de meses passados para busca do historico
)

####
## Fim
#

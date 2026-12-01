####
## Predicao desercao (churn)

#### Setup ####
setwd(paste0(Sys.getenv("DirProjetos"), "/gpc.predictive.desercao/"))
options(basicPackages = TRUE)
library(targets)
source("../gpc.predictive.factory/_Setup.R")

# Funcoes da fabrica de modelos preditivos
SourceFuncoesProjeto("gpc.predictive.factory")

# Busca ultima data
# dataRefereciaAtual <- DbDataMax("POS_KPI_CLIENTE_PF_MES")

# Executa pipeline de predicao
RunPipeline(
  targetModel = "DESERCAO",          # Nome do alvo do modelo
  dataReferencia = ymd("2026-09-01"), # Data de referencia
  predictionHorizon = 3L,           # Quantidade de meses do horizonte de predicao
  summaryWindow = 6L,              # Quantidade de meses passados para agregacoes
  landmarkWindow = 36L              # Quantidade de meses passados para historico
)
####
## Fim
#
-- Para aceitar caracteres especiais na execucao de scripts
SET DEFINE OFF;

-- Aceita quebra de linha para campo DESCRIPTION
SET SQLBLANKLINES ON;

-- Inicia a gravacao do log de saida
SPOOL /soft/bdq/log/ufrgs/gpc.predictive.factory/oracle/create_table_predictive_factory.log

-- ML_LIBRARY_METHOD
@@create_table_predictive_factory_ML_LIBRARY_METHOD.sql

-- ML_LIBRARY_ARTIFACT
@@create_table_predictive_factory_ML_LIBRARY_ARTIFACT.sql

-- ML_FEATURE_GENERATION
@@create_table_predictive_factory_ML_FEATURE_GENERATION.sql

-- ML_FEATURE_LINEAGE
@@create_table_predictive_factory_ML_FEATURE_LINEAGE.sql

-- ML_FEATURE_STORE
@@create_table_predictive_factory_ML_FEATURE_STORE.sql

-- ML_MODEL_REGISTRY
@@create_table_predictive_factory_ML_MODEL_REGISTRY.sql

-- ML_MODEL_ARTIFACT
@@create_table_predictive_factory_ML_MODEL_ARTIFACT.sql

-- ML_MODEL_TARGET
@@create_table_predictive_factory_ML_MODEL_TARGET.sql

-- ML_MODEL_PREDICTION
@@create_table_predictive_factory_ML_MODEL_PREDICTION.sql

-- Encerra a gravacao do log
SPOOL OFF;

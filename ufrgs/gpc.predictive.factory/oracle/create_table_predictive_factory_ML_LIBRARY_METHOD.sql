/*
#' @title Criação da tabela ML_LIBRARY_METHOD e carga inicial dos métodos
#'
#' @description
#' Cria o catálogo de métodos (algoritmos, métricas e técnicas) do predictive.factory e
#' carrega os métodos usados pelos artefatos essenciais. Os contratos JSON dos artefatos
#' referenciam cada método pelo identificador `ID_ML_LIBRARY_METHOD`.
#'
#' @details
#' A tabela substitui `ML_EXPLANATION_METHOD`, `ML_LEARNING_TASK` e
#' `ML_SAMPLING_STRATEGY`. O método não recebe categoria: o papel de cada uso é declarado
#' no contrato do artefato, no campo `method_role`, pois um mesmo método pode servir a
#' tarefas diferentes.
#'
#' Etapas:
#'
#' 1. Cria a tabela, com a descrição em CLOB armazenada na linha.
#' 1. Cria o índice e as restrições de chave primária, de nome único e de estágio.
#' 1. Inclui os métodos `XGBOOST`, `PR_AUC`, `ROC_AUC`, `SENSITIVITY`, `SPECIFICITY`,
#'     `ACCURACY` e `BAYESIAN_OPTIMIZATION`, com estágio `BUILT_IN`.
#'
#' Dependências: nenhuma.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de metodos
CREATE TABLE ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD NUMBER(4)          NOT NULL,
  METHOD_NAME          VARCHAR2(60 BYTE)  NOT NULL,
  METHOD_LITERATURE    VARCHAR2(100 BYTE) NOT NULL,
  METHOD_STAGE         VARCHAR2(15 BYTE)  NOT NULL,
  METHOD_DESCRIPTION   CLOB               NOT NULL
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'LIBRARY',
  TABLE_LIFECYCLE 'ACTIVE'
)
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
NOCOMPRESS
NO INMEMORY
LOB (METHOD_DESCRIPTION) STORE AS SECUREFILE LOB_ML_LIBRARY_METHOD_DESCRIPTION (
  TABLESPACE BDQ_001_DUUD
  ENABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_LIBRARY_METHOD
ON ML_LIBRARY_METHOD (ID_ML_LIBRARY_METHOD)
TABLESPACE BDQ_001_IUUB
PCTFREE 0
INITRANS 2
STORAGE (BUFFER_POOL DEFAULT)
LOGGING
NOCOMPRESS
NOPARALLEL;

-- Restricoes
ALTER TABLE ML_LIBRARY_METHOD ADD (
  -- PK_ML_LIBRARY_METHOD
  CONSTRAINT PK_ML_LIBRARY_METHOD
    PRIMARY KEY (ID_ML_LIBRARY_METHOD)
    USING INDEX PK_ML_LIBRARY_METHOD
    ENABLE VALIDATE,
  -- UK_ML_LIBRARY_METHOD_NAME
  CONSTRAINT UK_ML_LIBRARY_METHOD_NAME
    UNIQUE (METHOD_NAME)
    ENABLE VALIDATE,
  -- CK_ML_LIBRARY_METHOD_STAGE
  CONSTRAINT CK_ML_LIBRARY_METHOD_STAGE CHECK (
    METHOD_STAGE IN (
      'EXTENSIBLE',
      'BACKLOG',
      'RESEARCH',
      'DEVELOPMENT',
      'BUILT_IN',
      'DEPRECATED',
      'RETIRED'
    )
  ) ENABLE VALIDATE
);

-- Carga inicial dos metodos usados pelos artefatos essenciais
INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  1, 'XGBOOST', 'EXTREME GRADIENT BOOSTING', 'BUILT_IN',
  q'~**Definição Matemática**
Ensemble aditivo de $K$ árvores de regressão ajustadas sequencialmente por boosting de gradiente, com regularização da complexidade de cada árvore:
$$\hat{y}_i = \sum_{k=1}^{K} f_k(x_i), \qquad \mathcal{L} = \sum_{i} l(y_i, \hat{y}_i) + \sum_{k} \Omega(f_k), \qquad \Omega(f) = \gamma T + \tfrac{1}{2} \lambda \lVert w \rVert^2$$
em que $T$ é o número de folhas e $w$ o vetor de pesos das folhas.

**Interpretação**
Cada nova árvore aproxima o gradiente da função de perda em relação à predição corrente; $\gamma$ e $\lambda$ controlam o sobreajuste.

**Referências**
1. CHEN, T.; GUESTRIN, C. XGBoost: A Scalable Tree Boosting System. *Proceedings of the 22nd ACM SIGKDD International Conference on Knowledge Discovery and Data Mining*, p. 785-794, 2016. DOI: 10.1145/2939672.2939785.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  2, 'PR_AUC', 'AREA UNDER THE PRECISION-RECALL CURVE', 'BUILT_IN',
  q'~**Definição Matemática**
Área sob a curva de precisão ($P$) em função da revocação ($R$), percorrendo todos os limiares de decisão:
$$\text{PR-AUC} = \int_0^1 P(R)\, dR, \qquad P = \frac{TP}{TP + FP}, \qquad R = \frac{TP}{TP + FN}$$

**Interpretação**
Concentra a avaliação na classe positiva; é mais informativa que a ROC-AUC quando as classes são desbalanceadas. O valor de referência de um classificador aleatório é a prevalência da classe positiva.

**Referências**
1. DAVIS, J.; GOADRICH, M. The Relationship Between Precision-Recall and ROC Curves. *Proceedings of the 23rd International Conference on Machine Learning*, p. 233-240, 2006.
2. SAITO, T.; REHMSMEIER, M. The Precision-Recall Plot Is More Informative than the ROC Plot When Evaluating Binary Classifiers on Imbalanced Datasets. *PLoS ONE*, 10(3), e0118432, 2015.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  3, 'ROC_AUC', 'AREA UNDER THE RECEIVER OPERATING CHARACTERISTIC CURVE', 'BUILT_IN',
  q'~**Definição Matemática**
Área sob a curva da taxa de verdadeiros positivos ($TPR$) em função da taxa de falsos positivos ($FPR$), equivalente à probabilidade de um positivo receber escore maior que um negativo:
$$\text{ROC-AUC} = \int_0^1 TPR\, d(FPR) = P\big(s(x^{+}) > s(x^{-})\big)$$

**Interpretação**
Mede a capacidade de ordenação do modelo independentemente do limiar; o valor 0,5 corresponde a um classificador aleatório.

**Referências**
1. FAWCETT, T. An Introduction to ROC Analysis. *Pattern Recognition Letters*, 27(8), p. 861-874, 2006.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  4, 'SENSITIVITY', 'SENSITIVITY (TRUE POSITIVE RATE)', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de positivos corretamente classificados, para um limiar de decisão fixado:
$$\text{Sensitivity} = \frac{TP}{TP + FN}$$

**Interpretação**
Indica quantos eventos reais o modelo identifica; também denominada revocação (*recall*).

**Referências**
1. ALTMAN, D. G.; BLAND, J. M. Diagnostic Tests 1: Sensitivity and Specificity. *BMJ*, 308(6943), p. 1552, 1994.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  5, 'SPECIFICITY', 'SPECIFICITY (TRUE NEGATIVE RATE)', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de negativos corretamente classificados, para um limiar de decisão fixado:
$$\text{Specificity} = \frac{TN}{TN + FP}$$

**Interpretação**
Indica quantos não eventos o modelo preserva como negativos; complementa a sensibilidade.

**Referências**
1. ALTMAN, D. G.; BLAND, J. M. Diagnostic Tests 1: Sensitivity and Specificity. *BMJ*, 308(6943), p. 1552, 1994.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  6, 'ACCURACY', 'ACCURACY', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de classificações corretas, para um limiar de decisão fixado:
$$\text{Accuracy} = \frac{TP + TN}{TP + TN + FP + FN}$$

**Interpretação**
Em classes desbalanceadas, a acurácia é dominada pela classe majoritária e deve ser lida em conjunto com sensibilidade, especificidade e PR-AUC.

**Referências**
1. JAPKOWICZ, N.; SHAH, M. *Evaluating Learning Algorithms: A Classification Perspective*. Cambridge University Press, 2011.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  7, 'BAYESIAN_OPTIMIZATION', 'BAYESIAN OPTIMIZATION WITH GAUSSIAN PROCESSES', 'BUILT_IN',
  q'~**Definição Matemática**
Otimização sequencial de uma função custosa $f$ por meio de um modelo substituto, em geral um processo gaussiano, e de uma função de aquisição $\alpha$ que escolhe o próximo ponto avaliado:
$$x_{t+1} = \arg\max_{x} \, \alpha(x \mid \mathcal{D}_t), \qquad \mathcal{D}_t = \{(x_j, f(x_j))\}_{j=1}^{t}$$

**Interpretação**
Equilibra exploração e aproveitamento do espaço de hiperparâmetros, reduzindo o número de ajustes do modelo necessários.

**Referências**
1. SNOEK, J.; LAROCHELLE, H.; ADAMS, R. P. Practical Bayesian Optimization of Machine Learning Algorithms. *Advances in Neural Information Processing Systems*, 25, 2012.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  8, 'ZERO_VARIANCE_FILTER', 'ZERO VARIANCE FILTER', 'BUILT_IN',
  q'~**Definição Matemática**
Remove a feature $x_j$ quando ela é constante na base de treino:
$$\operatorname{Var}(x_j) = 0 \iff x_{ij} = x_{1j} \;\; \forall i$$

**Interpretação**
Feature constante não contém informação para separar as classes. É um filtro não supervisionado: não consulta o target.

**Referências**
1. KUHN, M.; JOHNSON, K. *Feature Engineering and Selection: A Practical Approach for Predictive Models*. Chapman and Hall/CRC, 2019.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  9, 'NEAR_ZERO_VARIANCE_FILTER', 'NEAR ZERO VARIANCE FILTER (MODAL FREQUENCY)', 'BUILT_IN',
  q'~**Definição Matemática**
Remove a feature $x_j$ quando a frequência relativa da sua moda atinge o limiar $\tau$ na base de treino:
$$\max_{v} \frac{1}{n} \sum_{i=1}^{n} \mathbb{1}(x_{ij} = v) \ge \tau$$

**Interpretação**
Feature quase constante tem pouca informação e pode causar instabilidade na reamostragem. No projeto, $\tau = 0{,}995$.

**Referências**
1. KUHN, M.; JOHNSON, K. *Feature Engineering and Selection: A Practical Approach for Predictive Models*. Chapman and Hall/CRC, 2019.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  10, 'CORRELATION_FILTER', 'CORRELATION FILTER', 'BUILT_IN',
  q'~**Definição Matemática**
Para cada par de features $(x_j, x_k)$ com correlação absoluta igual ou superior ao limiar $\rho$ na base de treino, mantém apenas uma:
$$|r(x_j, x_k)| \ge \rho \Rightarrow \text{remover } x_j \text{ ou } x_k$$

**Interpretação**
Features redundantes não acrescentam informação e dificultam a interpretação das importâncias. No projeto, $\rho = 0{,}995$.

**Referências**
1. GUYON, I.; ELISSEEFF, A. An Introduction to Variable and Feature Selection. *Journal of Machine Learning Research*, 3, p. 1157-1182, 2003.~'
);

-- Efetivacao da carga
COMMIT;

-- Fim

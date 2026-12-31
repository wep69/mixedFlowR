# Estado da arte do mixedFlowR

Consulta documental em 13/12/2026. Versões observadas nos índices oficiais retornados na consulta, não versões instaladas nem matriz de compatibilidade. Os índices podem estar em cache; brms apresentou 2.23.0 em uma página antiga, 2.24.0 nos checks e 2.24.1 no índice mais recente. gamlss2 foi observado no R-universe.

| Pacote | Versão observada | Aplicação e limite |
|---|---|---|
| [lme4](https://cran.r-project.org/web/packages/lme4/index.html) | 2.1-0 | LMM/GLMM; covariâncias estruturadas; validar compatibilidade 2.x |
| [glmmTMB](https://cran.r-project.org/web/packages/glmmTMB/index.html) | 1.1.15.2 | GLMM, componentes cond/zi/disp; compatibilidade TMB |
| [nlme](https://cran.r-project.org/web/packages/nlme/index.html) | 3.1-173 | LMM e NLMM; correlação residual e heterogeneidade |
| [lmerTest](https://cran.r-project.org/web/packages/lmerTest/index.html) | 3.2-1 | Satterthwaite e KR via pbkrtest para lmer |
| [pbkrtest](https://cran.r-project.org/web/packages/pbkrtest/index.html) | 0.5.5 | KR, Satterthwaite e bootstrap paramétrico em classes suportadas |
| [clubSandwich](https://cran.r-project.org/web/packages/clubSandwich/index.html) | 0.7.1 | Covariância CR2 e inferência por clusters; testar ordem S3 |
| [robustlmm](https://cran.r-project.org/web/packages/robustlmm/index.html) | 3.5.1-1 | Estimação resistente à contaminação; não confundir com CR2 |
| [confintROB](https://cran.r-project.org/web/packages/confintROB/index.html) | 1.2 | IC de LMM clássicos e resistentes; validar argumentos e estimandos |
| [brms](https://cran.r-project.org/web/packages/brms/index.html) | 2.24.1 | Modelagem Bayes via Stan; posterior não equivale a IC frequentista |
| [SpATS](https://cran.r-project.org/web/packages/SpATS/index.html) | 1.0-20 | Tendência espacial por P-splines em duas dimensões |
| [sommer](https://cran.r-project.org/web/packages/sommer/index.html) | 4.5.32 | Equações de modelos mistos, GxE e genética quantitativa |
| [gamlss](https://cran.r-project.org/web/packages/gamlss/index.html) | 5.5-5 | Modelagem de parâmetros da distribuição |
| [gamlss2](https://gamlss-dev.r-universe.dev/gamlss2) | 0.1-0 | Infraestrutura de regressão distribucional; versão R-universe observada, não confirmar CRAN |
| [emmeans](https://cran.r-project.org/web/packages/emmeans/index.html) | 2.0.5 | EMMs, contrastes, tendências, estimabilidade e CLD |
| [marginaleffects](https://cran.r-project.org/web/packages/marginaleffects/index.html) | 1.0.0 | Predições, comparações e inclinações; estimando e ponderação explícitos |
| [parameters](https://cran.r-project.org/web/packages/parameters/index.html) | 0.31.0 | Extração de parâmetros; conferir método de IC |
| [performance](https://cran.r-project.org/web/packages/performance/index.html) | 0.20.0 | Diagnósticos e métricas, não substitui diagnóstico por motor |
| [broom.mixed](https://cran.r-project.org/web/packages/broom.mixed/index.html) | 0.2.9.7 | Tidy/augment/glance; preservar componente e unidade |
| [ggeffects](https://cran.r-project.org/web/packages/ggeffects/index.html) | 2.4.0 | Predições ajustadas em formato tidy e gráficos |
| [lmeresampler](https://cran.r-project.org/web/packages/lmeresampler/index.html) | 0.2.4 | Bootstrap de LMM aninhados lme4/nlme |
| [RLRsim](https://cran.r-project.org/web/packages/RLRsim/index.html) | 3.1-9 | RLRT simulado sob condições específicas |

## Decisões metodológicas

- KR e Satterthwaite não são graus de liberdade universais para todo GLMM. Para lmer, delegar a lmerTest/pbkrtest; para nlme, preservar o método de denominador documentado pelo motor; para glmmTMB, verificar o suporte da versão e componente, e distinguir Wald assintótico de correções para LMM. Para outros motores, não produzir p frequentista artificial. A revisão sistemática de 2025 ([PMID 40451478](https://pubmed.ncbi.nlm.nih.gov/40451478/)) mostra dependência do desempenho em poucos clusters. A extrapolação para parcelas agrícolas requer simulação própria. Qiu e colaboradores (2024), [DOI 10.1002/sim.9950](https://doi.org/10.1002/sim.9950), investigam GLMM com poucos clusters.
- Testes de variância nula estão no limite paramétrico. Crainiceanu e Ruppert (2004), [DOI 10.1111/j.1467-9868.2004.00438.x](https://doi.org/10.1111/j.1467-9868.2004.00438.x), mostram limitações de misturas assintóticas. RLRsim somente quando suas condições se aplicam; bootstrap sob o modelo nulo em estruturas complexas.
- Loy e Korobova, [Bootstrapping Clustered Data in R using lmeresampler](https://journal.r-project.org/articles/RJ-2023-015/), documentam métodos paramétrico, casos, resíduos, REB e wild para LMM aninhados. Não transpor mecanicamente a GLMM, desenhos cruzados ou poucos blocos.
- BLUP é predição condicional com encolhimento dependente da informação e da variância; IC de componente não é intervalo de predição do efeito de um bloco. Caterpillar deve declarar o alvo e o tratamento da incerteza dos hiperparâmetros. Busca específica recente sobre comunicação de efeitos aleatórios ainda incompleta.
- Letras: [documentação CLD emmeans](https://rvlenth.github.io/emmeans/reference/CLD.emmGrid.html). Letras compartilhadas expressam não rejeição, não equivalência. Não misturar famílias; letras de fatores A/B/C representam comparações condicionais distintas.
- [Métodos downstream glmmTMB](https://glmmtmb.github.io/glmmTMB/reference/downstream_methods.html): selecionar explicitamente cond/zi/disp; a resposta marginal pode exigir outro estimando. [Modelos emmeans](https://rvlenth.github.io/emmeans/articles/models.html) documentam opções por classe.
- Transformar coeficiente em razão de taxas ou odds não é o mesmo que inverter o link de uma média. Fixar escala de estimação, teste e apresentação; descrever nível de referência e contrastes.

## Limites

Levantamento documental inicial, não revisão sistemática nem benchmark executado. Os artigos fundadores anteriores permanecem em vignettes/references.bib e no CSV histórico; sua dupla verificação original não foi repetida integralmente. Não houve confirmação de compatibilidade de todas as versões em conjunto.

## Complemento 02A

A matriz `audit/engine_capability_matrix_02A.csv` documenta 24 combinações de motor e capacidade, com camada de covariância, restrições, fonte e estágio. lme4 2.x e robustlmm recentes documentam estruturas aleatórias parametrizadas; não são sinônimo de R residual. nlme mantém funções próprias de correlação e variância. glmmTMB distingue dispersão e efeitos latentes; a identificação pode exigir restrição explícita. A documentação recente de sommer permite avaliar produtos de Kronecker com três ou mais fatores em mmes/vsm, com escala global identificável; a extensão GLMM requer validação própria. mmrm 0.3.19 é candidato adicional marginal, não substituto de efeitos aleatórios de parcelas e blocos. Fontes HTML oficiais e limites constam no relatório 02A e no registro de fontes.

## Complemento 02B

A revisão direcionada de inferência com poucos blocos, fronteira, ICC, bootstrap, predição de efeitos aleatórios e pseudorrepetição está em `audit/RELATORIO_02B.md`. O catálogo `audit/scientific_evidence_02B.csv` inclui 16 artigos e quatro fontes oficiais de software, incluindo estudos agronômicos de 2026. Os 17 requisitos `audit/method_requirements_02B.csv` vinculam evidência, subfase, cenário e teste de aceitação. A revisão não demonstra desempenho do mixedFlowR; a validação em R permanece local e pendente.

## Complemento 03B

O manual glmmTMB 1.1.15.2 documenta Anova II/III com ddf assintótico, Satterthwaite ou Kenward-Roger. Há restrições para KR, parâmetros mapeados e componentes não condicionais; o pacote adota apenas Gaussian identity elegível até testes locais. Ver https://cran.r-project.org/web/packages/glmmTMB/refman/glmmTMB.html. O nlme documenta F marginal/sequencial, não equivalência universal a II/III. Ver https://search.r-project.org/CRAN/refmans/nlme/html/anova.lme.html.


## Covariâncias e repetição dupla (03I a 03K)

Documentação oficial consultada em 13/12/2026. O `nlme` combina funções `varFunc` e correlações residuais; `glmmTMB` modela dispersão específica da família e covariâncias de componentes aleatórios. `sommer` 4.5.32 documenta produtos de Kronecker em `vsm` e chaves de pareamento explícitas em `mmes`. As rotas candidatas do mixedFlowR preservam essa distinção. A versão instalada, as matrizes estimadas, a convergência e a validade inferencial serão avaliadas no PC local. Ver audit/RELATORIO_03I_03K.md para links e restrições.

## Complemento 03L a 03N

A documentação oficial de sommer 4.5.32 confirma a composição de fatores vsm, REML exato e covmatrix_mmes para matrizes de coordenadas e erros padrão delta. O nlme oferece getVarCov para covariância condicional e métodos ACF e Variogram para resíduos normalizados. Consulte audit/RELATORIO_03L_03N.md para URLs e limites de implementação. Nenhum teste numérico foi executado.

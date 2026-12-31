# Relatório das subfases 09D, 10A e 10B

Versão 0.1.0.9048. Data de desenvolvimento 13/12/2026. Base 0.1.0.9045.

## 09D

Integração da análise em lote: testes de especificação de hipóteses, preservação de famílias incompletas por termo e script independente de equivalência serial/PSOCK para pacote instalado. Os testes não foram executados em R. As três funções públicas do lote e as 77 anteriores permanecem inalteradas.

## 10A

O executor consolidado chama 28 cenários (25 estocásticos candidatos e três guardas determinísticas). As quatro rotas históricas agregadas foram substituídas no executor principal por rotas por réplica. Os 12 cenários estocásticos e três guardas de 03N são reutilizados. Há nove novos identificadores com código candidato. A matriz `simulation_scope_10A.csv` registra explicitamente lacunas de cobertura e não certifica a implementação completa do desenho original.

O SIM24 contém nulo completo e parcial entre respostas correlacionadas: Tukey/CLD para resposta inteiramente nula, BH/BY para três hipóteses omnibus e cobertura de IC bootstrap para um coeficiente nulo. FDP de família vazia = 0; falha, ausência de P ou convergência não verificada é adversa na análise conservadora. A média do FDP é avaliada por limite de Hoeffding unilateral de 95%; FWER, cobertura e sucesso por limites binomiais exatos. Os comparadores ingênuos são descritivos, não critérios para validar o método correto. A triagem não dá aprovação global e exige revisão das lacunas e dos limiares específicos de recuperação de parâmetros, ainda não definidos. A ocorrência de singularidade é registrada, sem eliminação silenciosa. SIM25, SIM27 e SIM28 examinam pseudorrepetição determinística; SIM26 compara modelos hierárquicos e LM ingênuo.

Foi escolhido 5000 como mínimo de réplicas externas por configuração para a triagem confirmatória e 999 para bootstrap interno em SIM05/SIM24. Esses números são critérios operacionais previamente declarados, não garantia de precisão nem custo aceitável em todo equipamento. Pilotos menores não aprovam gates. Nos novos cenários há registro de tentativas individuais, erros de extração, avisos capturados pelo executor, indicadores de convergência e falhas. Avisos capturados internamente pelos motores e diagnósticos nem sempre estão disponíveis. A rota bootstrap guarda contagens e taxas internas quando disponíveis, não todas as matrizes de reamostragem. O executor é serial entre cenários; as simulações completas com bootstrap aninhado podem ser computacionalmente exigentes.

## 10B

Seis blocos diferenciais adicionais em `tests/testthat/test-numerical-contracts-10B.R`: N01, N02/N03, N04 (nlme e glmmTMB), N05/N06 e N07. Ajustes nativos independentes sempre que praticável; tolerâncias 1e-8 + 1e-6*abs(referência) no mesmo motor e 1e-5 + 1e-4*abs(referência) para modelos gaussianos ML equivalentes entre motores. Verificações de nomes, dimensões e finitude impedem comparações vazias. N08 e N09 reaproveitam testes de bootstrap e pseudorrepetição anteriores, incluindo PSOCK; N10 não constitui equivalência genérica. CR2 é avaliada inicialmente para a matriz de covariância, não para todos os graus de liberdade e testes do contrato. Nenhuma tolerância foi calibrada retrospectivamente para forçar aprovação.

## Documentação consultada

- SpATS, predict.SpATS: https://search.r-project.org/CRAN/refmans/SpATS/help/predict.SpATS.html
- gamlss, coef.gamlss: https://search.r-project.org/CRAN/refmans/gamlss/html/coef.gamlss.html
- sommer, GxE: https://cran.r-project.org/web/packages/sommer/vignettes/sommer.gxe.html

Essas fontes orientam as rotas, não demonstram sua execução. SIM10 e SIM11 devem verificar as coordenadas e os nomes retornados pela versão instalada. Não se equipara a matriz de coeficientes de posto reduzido à matriz de covariância ambiental sem uma transformação verificada.

## Validação

R e Rscript indisponíveis. A validação de sintaxe real, unitária, numérica, científica e R CMD check permanece adiada conforme instrução. Os artefatos estáticos e o manifesto são verificados separadamente. Nenhuma versão foi publicada; nenhum gate científico recebeu aprovação. Próximas subfases 10C a 10E: documentação, dependências e preparação dos gates locais.

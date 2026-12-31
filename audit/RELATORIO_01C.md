# Subfase 01C do mixedFlowR

Versão candidata 0.1.0.9003. Base 0.1.0.9002. Validação R integral reservada ao PC local, conforme solicitação.

## Implementação

- Captura da amostra efetiva por identificadores de linha, resposta, pesos e offsets em lmer, glmer, glmmTMB e lme. A extração não certificada falha explicitamente em comparações. A identificação por row names exige que o usuário preserve identificadores estáveis da origem, inclusive ao preparar conjuntos separados.
- Reauditoria das unidades de randomização após omissão de observações, com preservação dos níveis de tratamento inicialmente declarados. O objeto mantém a auditoria de entrada e a auditoria efetiva. Uma contagem não comprova independência nem valida a estrutura de covariância.
- Comparação por informação exige mesmo motor, família, link, transformação da resposta, pesos, offsets, amostra e método de estimação. REML exige mesma matriz fixa. Comparações entre famílias, motores ou modelos não lineares ficam explicitamente bloqueadas nesta fase, mesmo quando poderiam ser justificadas mediante verificações adicionais. A convergência de nlme permanece desconhecida, não presumida.
- LRT de efeitos fixos, KR e bootstrap restritos inicialmente a dois lmer aninhados, mesma estrutura aleatória e mesmo conjunto de observações. LRT e PB exigem ML, KR exige REML explícito. Sem refit silencioso. LRT de componentes de variância não utiliza qui-quadrado convencional. Testes em outros motores e no limite paramétrico permanecem para subfases seguintes.
- Alinhamento de IDs dos clusters de vcovCR com linhas usadas. A independência dos clusters é uma declaração científica, não inferida pelo código. Diagnósticos de influência e contaminação ainda precisam de auditoria de alinhamento e ordenação.
- Mantidas as 77 exportações e assinaturas. As novas restrições mudam o comportamento de comparações previamente aceitas sem verificação; não são uma remoção da API. NEWS e exemplos selecionados foram atualizados. A documentação compilada e todas as vinhetas serão verificadas localmente.

## Evidência

15 de 15 verificações estáticas executáveis aprovadas (17 verificações registradas, duas indisponíveis pela ausência de R). Oito blocos de testes adicionados em test-model-comparison.R, ainda não executados. Não foram executados parse R, R CMD check, testes estatísticos, simulações ou renderização de vinhetas. Nenhuma aprovação de release. Cenários planejados SIM01 a SIM28 e 22 gates permanecem sem alteração.

## Fontes oficiais consultadas

- lme4, merMod-class: https://lme4.github.io/lme4/reference/merMod-class.html (refit automático por ML).
- nlme, getData.lme: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/getData.lme.html (dados com subset e na.action).
- glmmTMB, descrição do objeto e opção REML: https://glmmtmb.github.io/glmmTMB/articles/hacking.html e https://glmmtmb.github.io/glmmTMB/reference/glmmTMB.html.
- pbkrtest, manual: https://cran.r-project.org/web/packages/pbkrtest/refman/pbkrtest.html (mesma estrutura de covariância e testes de efeitos fixos).

## Pendências específicas

A confirmação de nobs, getData, modelInfo, matrizes, atributos e métodos de pesos/offsets entre versões exige execução local. Para modelos glmmTMB com componentes de dispersão e zero-inflação, revisar offsets específicos, parametrização, pesos binomiais e aproximações. Para nlme, confirmar o alinhamento dos dados extraídos em casos de subset, na.exclude, funções de variância e covariâncias. A triagem de pseudorrepetição não detecta automaticamente todos os confundimentos espaciais ou temporais. Próxima subfase 01D: contratos de proveniência dos motores, alinhamento de resíduos, compatibilidade de dependências e encerramento da auditoria inicial.

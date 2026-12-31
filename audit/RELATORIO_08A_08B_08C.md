# Relatório das subfases 08A, 08B e 08C

Versão candidata 0.1.0.9039, base 0.1.0.9036. Validação em R adiada para o PC local. O código não foi executado em R.

## Implementação

08A. A rota paramétrica serial usa simulate e refit nativos, mantendo os dados de delineamento, matriz fixa, agrupamentos e estrutura aleatória, com nova realização dos efeitos aleatórios. Não reamostra linhas isoladas. Registra por tentativa o estágio de falha, mensagens, avisos, convergência, singularidade (quando identificável) e número de estimandos finitos. Verifica identidade das linhas de análise, covariáveis, pesos, offset, matriz do modelo e grupos de lme4; glmmTMB exige resposta numérica simples e dados originais completos, verifica resposta simulada, matrizes de submodelos, família e chaves de covariância. O refit de glmmTMB é experimental e não certifica equivalência para estruturas complexas. Sem substituição de motor. A auditoria de delineamento bloqueia riscos conhecidos e exige declaração no modo error. Sem delineamento declarado no modo warn, emite alerta. Ausência de replicação não é corrigida por bootstrap. A rota confintROB >= 1.2 continua delegada, limitada a fixos em modelos gaussianos elegíveis; verifica alinhamento e não aceita dividir grupos ajustados em clusters supostamente independentes. Não fornece ledger completo. Em poucos grupos, alertas são triagem, não certificação.

08B. Fixed mantém coeficientes condicionais na escala nativa do link. Variance mantém os SDs históricos para lme4; covariance fornece chaves de variância, SD, covariância e correlação. VPC e ICC só em lmer gaussiano sem pesos com interceptos aleatórios independentes e resíduo iid. ICC exige grupos compartilhados explícitos. Correlações indefinidas não recebem IC. Singularidades convergentes permanecem na distribuição. O número solicitado não é o válido. Percentis pontuais exigem 20 valores finitos e pelo menos a fração min_valid (padrão 0,95). Critério operacional, não prova de cobertura; para inferência use muitas mais réplicas. Tabelas de bootstrap acrescentam estimativa, contagens e método. RNG local com withr.

08C. EMMs, contrastes e probabilidades usam emmeans em cada ajuste, com chaves estáveis. Response em EMM é transformação inversa após cálculo na escala do link; contrastes em response são diferenças entre médias transformadas, não razões. Probabilidades binomiais são médias condicionais com efeitos aleatórios em zero. Predições pontuais na escala do link ou resposta, com auditoria anexada. Não são intervalos para observações futuras; predições condicionais com novos efeitos simulados não certificam erro de predição de um BLUP fixo. glmmTMB só aceita predição com re.form=NA neste candidato. Sem ajuste simultâneo dos ICs, sem FDR por bootstrap.

## Decisões e pendências

A nova rota audited não retorna objeto bootMer nativo (campo native NULL); use t0, t, confint e ledger. Alteração de compatibilidade documentada em NEWS e requer revisão na validação local. Chamadas legadas com B pequeno preservam réplicas mas omitem IC; argumentos de paralelização, reamostragem por cluster na rota paramétrica e níveis de predição não verificáveis são bloqueados. Wild/BCa têm saída nativa legada e não estão certificados. Não foram implementados adaptadores nlme, sommer ou modelos bayesianos, reamostragem hierárquica não paramétrica, integração sobre efeitos aleatórios, BLUPs com erro completo, estabilidade de letras, paralelização, ou comparação integrada de intervalos analíticos e bootstrap para todos os estimandos. Rotas antigas de tabelas e forests têm implementação própria e serão harmonizadas em 08D-08F. Testes e exemplos não foram executados. Rd sincronizado manualmente, regenerar roxygen2. O plano de validação e os 28 cenários existentes não são certificados nem ampliados por esta etapa. Nenhuma publicação.

## Fontes oficiais consultadas em 13/12/2026

- https://lme4.github.io/lme4/reference/simulate.merMod.html
- https://lme4.github.io/lme4/reference/refit.html
- https://glmmtmb.github.io/glmmTMB/reference/bootmer_methods.html
- https://glmmtmb.github.io/glmmTMB/reference/simulate.glmmTMB.html
- https://rvlenth.github.io/emmeans/reference/regrid.html
- https://rvlenth.github.io/emmeans/reference/ref_grid.html
- https://cran.r-project.org/web/packages/confintROB/refman/confintROB.html

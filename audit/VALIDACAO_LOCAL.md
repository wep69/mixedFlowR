# Validação local do candidato

Extrair ZIP em uma pasta nova. Usar R e Rtools compatíveis com a versão instalada no Windows 11; não sobrescrever a biblioteca original. Instalar dependências do DESCRIPTION em uma biblioteca isolada. Registrar sessionInfo(), packageVersion e ferramenta de compilação. Executar o script Python tools/validate_snapshot.py com R/Rscript no PATH e Python 3; ele cria uma cópia isolada, valida hashes, registra comandos/saídas e executa os quatro cenários históricos parciais, doze novos cenários estocásticos candidatos e três verificações determinísticas. Não é um gate completo SIM01-28.

Para o caminho Stan, consultar https://mc-stan.org/cmdstanr/articles/cmdstanr.html. Para cmdstanr, executar check_cmdstan_toolchain(), instalar CmdStan se necessário, registrar cmdstan_version() e rodar ajuste pequeno antes do modelo completo. Para rstan verificar instalação e compilar modelo mínimo. Não confundir presença de brms com ambiente Stan funcional. Não exigir compilador para extrair posterior de um brmsfit já ajustado. Repetir mixed_bayes, mixed_prior_predictive, mixed_posterior, mixed_pp_check e mixed_loo com dados pequenos e registrar diagnósticos de cadeias.

Para TMB/glmmTMB, registrar versões e avisos, reinstalar binários compatíveis ou recompilar glmmTMB contra TMB instalado em biblioteca isolada. Não ignorar avisos de ABI. Para clubSandwich, comparar duas ordens de carregamento em sessões limpas, com coef_test/vcovCR e equivalência numérica. Repetir espacial e Toeplitz, comparar Hessiana e código de otimização; não reduzir modelo automaticamente.

R CMD check sem erros/avisos, notas justificadas, testes diferenciais e toda a bateria simulada são necessários antes da promoção.

## Complemento da subfase 01D

Em sessão limpa do R, registrar `sessionInfo()`, avisos e mensagens ao carregar Matrix, TMB, glmmTMB e clubSandwich. Executar `glmmTMB::checkDepPackageVersion(warn = TRUE)` e conferir a compatibilidade Matrix/TMB conforme https://glmmtmb.github.io/glmmTMB/reference/reinstalling.html. Não reinstalar dependências automaticamente nem silenciar divergências; seguir as instruções oficiais, reiniciar R e repetir os testes. Registrar métodos S3 afetados por clubSandwich e comparar estimativas, erros padrão e testes antes/depois de carregar o pacote. Executar `test-provenance-alignment.R` junto à suíte, incluindo regressão do alinhamento de IDs com subset, na.omit e na.exclude e verificação dos vetores sem nomes contra o model frame nativo. Se um adaptador não comprovar alinhamento, manter bloqueado até corrigir e repetir. Verificar ausência de regressão nos objetos serializados. A checagem de versão não é suficiente para validar ABI ou convergência. Validar apenas ao final da sequência de desenvolvimento.

## Complemento 02C a 03B

Regenerar roxygen, testar `test-fixed-inference-03AB.R`, executar `audit/examples_03AB.R` e comparar com rotas nativas pelos contratos `numerical_contracts_02C.csv`. Verificar especialmente nomes de colunas DenDF nas versões instaladas, glmmTMB ddf e covariância, comportamento de na.action, avisos de perfil, singularidade e falhas de bootstrap. Congelar gates de simulação antes da execução. Nenhuma promoção de versão com bloqueios ou critérios indeterminados.

## Complemento 03L a 03N

Executar tests/testthat/test-covariance-03LMN.R, audit/examples_03LMN.R e tools/validate_snapshot.py --out PASTA_NOVA --replicates 5000. Um smoke test com poucas réplicas serve apenas para depurar. Conferir tabelas *_replicates.csv e *_summary.csv e preservar execution.json. Validar permutação e pareamento elemento a elemento, comparação com produtos de Kronecker de parâmetros conhecidos, estratos, fronteiras, convergência e cobertura. Verificar os casos ausentes na matriz de cenários; não aprovar gates com cenários ausentes, parciais ou indeterminados. O manifesto identifica o snapshot, não um commit novo do GitHub.

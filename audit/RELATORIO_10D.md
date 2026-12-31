# Relatório da subfase 10D

Versão 0.1.0.9050. Base `mixedFlowR_0.1.0.9049_10C.zip`. Data 13/12/2026.

## Implementação candidata

- A rotina `.mf_need` distingue ausência, falha de carregamento, versão insuficiente e versão não verificável. A condição `mixedflow_dependency_error` inclui pacote, funcionalidade, status e mensagem original. A versão é a do namespace carregado, não somente a versão em disco. Mínimos do DESCRIPTION são aplicados ao carregamento demandado; mínimos específicos de recursos permanecem em `.mf_need_version`.
- `mixed_capabilities()` mantém as três primeiras colunas e a assinatura, expandindo o catálogo para todos os 41 Suggests. `installed` indica carregamento do namespace, `present` indica presença detectada e `usable` indica carregamento e mínimo declarado atendidos. Os estados de carregamento não significam compatibilidade numérica. A função carrega namespaces e registra mensagens e avisos; não é uma sondagem sem efeitos de sessão. Não anexa os pacotes deliberadamente à search path.
- Os auxiliares de avaliação nativa deixam de omitir dependências ausentes, inclusive enhancer e gamlss.dist. A limpeza dos anexos temporários é registrada antes de anexar, inclusive quando a preparação falha. A formulação científica não é substituída.
- Declara grDevices em Imports e pkgdown em Suggests. Mantém dependências opcionais. A instalação auxiliar inclui pkgdown, sem atualizar versões automaticamente. O inventário textual identifica 199 pares distintos pacote/símbolo, inclusive algumas referências em expressões citadas; todos têm declaração ou pertencem ao R base. Não comprova exportação nem uso correto em runtime.
- A proveniência registra versão carregada quando disponível. A checagem binária nativa glmmTMB/TMB, existente desde 01D, é também chamada na rota de graus de liberdade glmmTMB. Incompatibilidade confirmada bloqueia; verificação indisponível permanece aviso e exige avaliação local. Não há comprovação da ABI Matrix/TMB.
- A rota Bayes rejeita backend mock e objetos sem ajuste Stan. As operações de posterior verificam a presença de brms, posterior, bayesplot ou loo conforme a função. A seleção do backend é registrada; brms decide seus requisitos nativos. Não exige compilador para ler amostras já obtidas. Não certifica a existência de amostras válidas em todos os formatos, nem a convergência MCMC, nem reimplementa Stan.
- `tools/validate_dependencies.R` registra duas ordens S3 em sessões independentes, versões, mensagens, ambiente proprietário de bread.mlm, checagem TMB e símbolos exportados. A identificação de proprietário desconhecido ou incompatibilidade confirmada gera falha. A comparação dos dois registros e a equivalência CR2 exigem revisão, não são aprovadas automaticamente. O conflito histórico R07 continua em aberto.
- Cinco blocos testthat novos: ausência e erro de carregamento sintético, versão insuficiente, condição estruturada, dependência auxiliar indisponível e proteção Bayes. Todos escritos, nenhum executado.

## Auditoria efetivamente realizada

15/15 verificações gerais estáticas executáveis; 10/10 documentais; 7/7 verificações adicionais de dependências. Comparação textual das 80 assinaturas com a versão anterior e identidade do NAMESPACE: aprovadas. 77 exports originais preservados. Não houve alteração deliberada nos algoritmos de estimação, nem flexibilização da auditoria experimental ou da pseudorrepetição. A alteração das rotas de dependência pode bloquear chamadas que antes prosseguiam com uma dependência auxiliar ausente, intencionalmente. O catálogo de capacidades passa a incluir dependências de desenvolvimento; chamadas que assumiam número fixo de linhas precisam se adaptar.

## Execução local

A partir da raiz do código extraído, executar em duas sessões independentes do R, após preparar as dependências e o Rtools compatível quando necessário. Não executar no ambiente de construção atual.

```powershell
Rscript --vanilla tools/validate_dependencies.R . ../dependency-evidence sandwich-first
Rscript --vanilla tools/validate_dependencies.R . ../dependency-evidence club-first
```

Conferir os dois arquivos s3, os inventários de dependências, versões, ABI e símbolos, os logs e sessionInfo. Um símbolo indisponível em uma rota opcional deve ser classificado segundo a rota e a versão instalada, não contado automaticamente como erro universal. A aprovação exige também testes diferenciais CR2 e o R CMD check. Para Bayes, validar separadamente backend, instalação Stan e ajuste mínimo de amostragem; os diagnósticos de R-hat, ESS e divergências precisam ser examinados. Nenhuma instalação ou atualização deve ocorrer durante a coleta de evidências.

## Fontes oficiais consultadas

- https://search.r-project.org/R/refmans/base/help/ns-load.html
- https://search.r-project.org/CRAN/refmans/glmmTMB/html/checkDepPackageVersion.html
- https://search.r-project.org/CRAN/refmans/brms/help/brm.html

## Pendências

R/Rscript ausentes e validação computacional reservada ao PC local por solicitação do usuário. Ausência de certificação das versões reais dos motores, conflito bread.mlm, ABI Matrix, toolchain Stan e C++17 quando aplicável, exportação de símbolos e funcionamento de todas as rotas condicionais. A auditoria textual não alcança todos os caminhos dinâmicos nem substitui R CMD check. As 28 rotas de simulação continuam candidatas e os 22 gates não estão certificados. Nenhuma promoção a 1.0.0. Próxima subfase 10E, validador local integrado e regras de aprovação.

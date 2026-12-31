# Subfases 03C a 03E

Versão candidata 0.1.0.9012. Base 0.1.0.9009. Validação computacional adiada para o PC local por decisão do autor.

## 03C Componentes de variância e ICC

- `mixed_table(m, "random", ci="none")` ativa o relatório longo com bloco, grupo, termos, componente do modelo, variância, DP, covariância e correlação. Sem argumentos adicionais permanece a saída nativa anterior.
- Estimativas candidatas para lme4, nlme e glmmTMB. Não se transforma dispersão não gaussiana em variância residual. O sigma-base de nlme com varFunc/corStruct e de modelos ponderados é rotulado como tal. A verificação nativa de convergência de nlme ainda é limitada; singularidade não é inferida por analogia.
- `proportions=TRUE` retorna VPC por estrato apenas para lmer gaussiano não ponderado, com interceptos aleatórios independentes e resíduos IID. `shared_groups` declara os estratos comuns a duas observações distintas, calculando ICC condicional aos efeitos fixos pela soma das VPCs compartilhadas. `character()` representa nenhuma partilha. Não se presume que toda combinação seja fisicamente possível: o usuário precisa informar quais estratos são efetivamente compartilhados. Em modelos de inclinação aleatória, pesos, GLMM e covariâncias estruturadas não há VPC/ICC constante automaticamente.
- `ci="bootstrap"` usa bootMer paramétrico com novos efeitos aleatórios, preservando matrizes de delineamento. Registra semente, número válido e indisponível por parâmetro, falhas nativas, mensagens e singularidades. Intervalos percentis são retidos se menos de 95% das réplicas ou menos de 20 forem válidas. Esse limiar é provisório, não um resultado de calibração. A singularidade não é descartada automaticamente; correlações com variância zero são indefinidas. Não há inferência de equivalência a partir de intervalos.

## 03D Predições de efeitos aleatórios

- `mixed_blup(m, format="table")` delega a extração em formato longo a lme4 e glmmTMB, mantendo componentes, grupos, termos e níveis. Mantém o formato nativo como padrão.
- Intervalos normais condicionais plug-in na escala do preditor linear, pontuais, com parâmetros estimados tratados como fixos. Não equivalem a intervalos completos de erro de predição nem a testes de efeitos fixos. Para LMM gaussiano as predições são médias condicionais empíricas; no GLMM são modas condicionais. Encolhimento é pooling parcial rumo a zero, não ausência de variação. A magnitude do encolhimento depende da estrutura e da informação disponível, não sendo resumida por um fator universal.
- A extensão do gráfico caterpillar a todos os grupos será feita na etapa 06. O gráfico legado continua limitado ao primeiro grupo; usar a tabela longa para examinar todos os grupos. Intervalos de predição com incerteza dos parâmetros e adaptação a outros motores permanecem pendentes.

## 03E Testes de variância na fronteira

- `mixed_compare(m, method="exact-RLRT", nsim=9999, seed=123)` delega a RLRsim::exactRLRT, com distribuição nula finita simulada, somente para um modelo lmer REML gaussiano com um intercepto aleatório, pesos unitários, resíduos IID, amostra identificável e dimensões verificadas. Verifica que a estrutura aleatória não é absorvida pela matriz fixa. Não usa qui-quadrado ordinário para variância nula. Mantém os demais métodos anteriores.
- Teste de múltiplos componentes, inclinações, GLMM e estruturas de covariância: não implementado nesta subfase; a rota não é extrapolada. Uma variância não significativa não autoriza remover estrato exigido pela randomização. Singularidade exige análise de sensibilidade.
- A dependência RLRsim entra em Suggests. O caminho falha explicitamente se não estiver disponível; compatibilidade com a versão local de lme4 requer teste.

## Pseudorrepetição e limites

Os novos caminhos usam o estado da auditoria do delineamento e a opção design_check="error". Esse modo bloqueia falta de declaração e riscos de replicação detectados, mas não certifica que o modelo representa todos os estratos necessários. A unidade de randomização não pode ser recuperada a partir da quantidade de linhas. Medidas repetidas, subamostras e dependência espacial exigem verificação adicional nas subfases 03G a 03N. Nenhum teste de variância substitui essa verificação.

## Evidências oficiais consultadas em 13/12/2026

- RLRsim, CRAN, versão 3.1-9, https://cran.r-project.org/package=RLRsim ; documentação de exactRLRT: https://search.r-project.org/CRAN/refmans/RLRsim/html/exactRLRT.html . A referência simulada finita exige a estrutura descrita pelo manual; a implementação é intencionalmente mais restrita.
- lme4, documentação de ranef: https://search.r-project.org/CRAN/refmans/lme4/html/ranef.html . Distingue média/moda condicional e DP condicional; usa-se conversão nativa para evitar suposições sobre atributos de múltiplos termos.
- glmmTMB, documentação de ranef: https://glmmtmb.github.io/glmmTMB/reference/ranef.glmmTMB.html . Mantém componentes condicional e de inflação de zeros.
- nlme, documentação de getVarCov: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/getVarCov.html . Comparador para teste local da covariância aleatória.

## Verificação e backlog

Doze blocos de testes adicionados em test-random-inference-03CDE.R. Não executados. Regenerar Rd com roxygen2 e executar testes, equivalência numérica, R CMD check e simulações ao final da sequência. Os intervalos de perfil para componentes de variância, bootstrap de outros motores, cobertura de ICC com slopes/GLMM, predição com incerteza completa e fronteira multicomponente continuam no backlog. Não foi realizada publicação nem validação estatística. Os critérios de comparação são candidatos e sujeitos a revisão.

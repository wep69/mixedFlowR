# Plano de evolução

Estimativas em horas de trabalho humano especializado, não previsão de entrega automática. Dependem de disponibilidade de R, dependências e volume das correções.

| Etapa | Subfases | Entrega | Esforço | Estado |
|---|---|---|---|---|
| 1 | 01A-01D | auditoria, proveniência, validação ambiente, correções de integridade | 12-20 h | 01A a 01D candidatas entregues, validação local pendente |
| 2 | 02A-02C | matriz oficial, revisão bibliográfica, equivalência motores | 12-24 h | 02A–02C documentadas; contratos candidatos, validação local pendente |
| 3 | 03A-03F | fixos, ANOVA, variâncias/ICC, BLUP, fronteira, textos PT/EN | 24-40 h | 03A-03F implementações candidatas parciais |
| 3 complementar | 03G-03N | medidas repetidas multidimensionais, variâncias, dependência espaço-temporal e validação | 48-88 h | 03G-03N candidatos parciais; validação local pendente |
| 4 | 04A-04D | CLD 1-3 fatores, famílias, estimabilidade, estratos e df | 16-28 h | 04A-04D candidatos; validação local pendente |
| 5 | 05A-05C | Tukey, Dunnett, planejados, FDR e validação | 10-18 h | 05A-05C candidatos; validação local pendente |
| 6 | 06A-06E | gráficos, forests, painéis, exportação e regressão visual | 20-36 h | 06A-06E candidatos; validação visual e bootstrap ampliado pendentes |
| 7 | 07A-07C | tabelas longas/largas, Word/Excel, notas | 12-20 h | candidatos; validação local e inspeção editorial pendentes |
| 8 | 08A-08F | bootstrap por estimando e motor, falhas, RNG, estabilidade | 32-56 h | 08A-08F candidatos parciais; validação local pendente |
| 9 | 09A-09D | lote, famílias inter-respostas, relatórios | 16-28 h | 09A-09C candidatos; 09D e validação local pendentes |
| 10 | 10A-10F | SIM01-28, testes diferenciais, roxygen, pkgdown e release | 32-64 h | pendente |

## Ampliação de escopo para medidas repetidas e dependência espaço-temporal

Revisão do plano em 13/12/2026. Na ampliação original, a versão de código era 0.1.0.9001. O acréscimo é planejamento, não implementação nem validação em R. Prioridade alta para os contratos de delineamento e para corrigir a função `mixed_spatiotemporal()`, que atualmente ajusta apenas um componente temporal e não recebe coordenadas espaciais. `mixed_spatial_covariance()` usa um único grupo espacial; investigar separação explícita de campos, ambientes e épocas. `mixed_covariance()` descreve uma estrutura de cada vez e `mixed_heterogeneity()` usa apenas `varIdent`; ampliar sem quebrar assinaturas existentes. Auditar lacunas no reconhecimento de níveis ausentes e intervalos irregulares em AR(1).

### Subfases adicionais antes da etapa 04

| Subfase | Entrega planejada | Esforço humano |
|---|---|---:|
| 03G | Auditoria multidimensional: unidade, identificador de parcela, até três eixos, aninhamento/cruzamento, ordem, distâncias, coordenadas e dados faltantes | 6-10 h |
| 03H | Medidas repetidas simples: DIC, DBC, DQL, parcelas subdivididas e demais delineamentos; tempo regular/irregular; comparação com motores nativos | 6-10 h |
| 03I | Variância heterogênea por tratamento, tempo, profundidade, ambiente e interações; funções de variância e dispersão; diagnóstico de identificabilidade | 6-10 h |
| 03J | Estruturas espaciais, grade regular e amostragem irregular, anisotropia, alcance, nugget e tendência; múltiplos campos | 6-12 h |
| 03K | Repetições duplas: estruturas separáveis tempo × profundidade, ano × época, linha × coluna; produtos de Kronecker e alternativas aditivas explicitamente distintas | 6-12 h |
| 03L | Repetições triplas: tempo × linha × coluna, tempo × profundidade × posição, ano × ciclo × época; suporte condicionado à capacidade e identificabilidade | 6-14 h |
| 03M | Inferência, EMMs, tendências, contrastes, IC, comparação de modelos e diagnósticos próprios de dependência | 6-10 h |
| 03N | Benchmarks e simulações complementares, testes negativos, documentação PT/EN e gates específicos | 6-10 h |

### Delineamento e identificação

Uma dimensão de repetição não é necessariamente um fator de tratamento ou um novo estrato de randomização. Distinguir parcela, subparcela, planta, ponto, profundidade, data, ambiente e subamostra técnica. Aceitar eixos temporais e espaciais simples, duplos e triplos, cruzados ou aninhados conforme protocolo. Exemplos: altura por visita; água do solo por tempo × profundidade; produtividade por ano × época; teor de água por tempo × profundidade × posição; parcelas georreferenciadas por tempo × linha × coluna. Ano e época podem representar calendário único ou dimensões cruzadas; não impor separabilidade. Amostras destrutivas de plantas diferentes não são repetição da mesma planta; registrar unidade compartilhada. Repetições independentes exigem unidades independentes. Verificar IDs globais ou compostos, chaves duplicadas, coordenadas coincidentes, lacunas, grade incompleta, ordenação, intervalos físicos, unidades e CRS quando pertinente. Não comprimir lacunas de AR(1); conservar níveis planejados. Não imputar ou excluir sem política explícita e relatório. Em análise por máxima verossimilhança, explicitar condições de ignorabilidade dos faltantes; prever sensibilidade a abandono informativo.

### Estruturas candidatas e capacidade dos motores

| Classe | Estruturas de interesse | Motor ou abordagem candidata |
|---|---|---|
| Temporal discreta | IID, DIAG, CS/CSH, AR1/ARH1, AR(p), ARMA(p,q), Toeplitz homogênea/heterogênea, UN | nlme (residual: AR1, ARMA, CS, corSymm com varIdent quando aplicável); glmmTMB (componentes estruturados); sommer (Gaussianos) |
| Temporal contínua | CAR1/OU, exponencial, Matérn, Gaussiana | nlme (CAR1, classes espaciais unidimensionais quando pertinentes), glmmTMB (OU e componentes baseados em distância), sommer candidato |
| Espacial contínua | exponencial, Gaussiana, esférica, linear, quadrática racional, Matérn; isotropia e anisotropia | nlme (corExp, corGaus, corSpher, corLin, corRatio); glmmTMB (exp, gau, mat); sommer candidato |
| Espacial discreta | AR1 × AR1, SAR, CAR, GMRF, matrizes conhecidas | sommer para Gaussianos; outros motores especializados sob avaliação |
| Tendência espacial | P-splines 2D, covariáveis ambientais, superfícies suaves | SpATS; não equivale a uma covariância residual espacial |
| Heterogeneidade residual | varIdent, varPower, varExp, varConstPower, varFixed, varComb; interação entre estratos | nlme; glmmTMB dispformula quando distribuição/parametrização permitir; sommer com estruturas residuais Gaussianas |
| Baixo posto e flexíveis | FA(k), RR, ante-dependência, Toeplitz bandada | motor e versão específicos; ante-dependência não confirmada como suporte nativo nos motores atuais |
| Dupla/tripla separável | AR1 × UN, AR1 × AR1, Matérn × AR1, AR1 × AR1 × AR1, UN × AR1 × DIAG | sommer: interface vsm() para produtos de Kronecker documentada; verificar layout e versão; outros motores somente após teste |
| Não separável | interação espaço-tempo, processos dinâmicos, covariância não estacionária | pesquisa e adaptadores especializados opcionais; não prometer suporte geral |

Suporte listado é candidato, não aprovação. glmmTMB marca algumas estruturas como experimentais. lme4: priorizar interceptos e inclinações aleatórias e avaliar estruturas nativas conforme versão; não confundir componentes G com covariância residual R. Para GLMM, a dispersão depende da família e componentes aleatórios são na escala latente; sem conversão automática para R gaussiana. Não substituir uma estrutura não suportada por independência, nem produto por soma, nem residual por latente. Falhar explicitamente, sugerir alternativa e exigir escolha do usuário. Usar limites de memória e número de parâmetros; reportar matriz semidefinida/definida positiva conforme componente e covariância marginal, condição numérica, singularidade e Hessiana. Variâncias ou correlações na fronteira exigem inferência apropriada. Documentar heterogeneidade, parametrização e escala.

### Contrato matemático

Para LMM: V = Z G Z^T + R. Para um bloco residual separável de duas dimensões, R = sigma² D (C2 ⊗ C1) D; para três, R = sigma² D (C3 ⊗ C2 ⊗ C1) D, com Cj matrizes de correlação e D diagonal de desvios relativos. Fixar escala dos fatores para evitar confundimento. Ordem de vetorização explícita; para células ausentes utilizar submatriz dos índices observados quando suportado, e jamais fabricar dados. Modelo aditivo soma componentes independentes e não é equivalente ao produto separável. UN com m níveis possui m(m+1)/2 parâmetros de covariância; impor avisos e verificar identificabilidade, não um limiar universal. Modelos não separáveis entram como pesquisa condicionada à viabilidade.

### Integração com as etapas originais

04/05: letras e contrastes condicionados ao eixo e aos demais fatores, famílias explícitas, sem seleção automática por P. Para tempo quantitativo, curvas, inclinações e contrastes entre tempos planejados, sem discretizar para forçar CLD. Quando houver mais de três fatores, painel/faceta e famílias explícitas, sem criar automaticamente um quarto alfabeto. EMMs observáveis ou modelados devem distinguir extrapolação e células não estimáveis. Reportar método de graus de liberdade e fragilidade em poucos blocos. 06: perfis individuais, médias com IC, superfícies tempo × profundidade, mapas por época, ACF/PACF de resíduos adequados, semivariogramas direcionais e espaço-temporais, heatmaps G/R/V, comparação observado/predito, anisotropia, intervalos e dados brutos. 07: tabela de parâmetros de variância/correlação, alcance/nugget, IC, critérios de informação e notas bilingues. 08: bootstrap que preserve blocos, séries e campos; simulação paramétrica da estrutura ajustada como opção prioritária quando compatível; reamostragem de clusters completos somente com unidades independentes suficientes; block bootstrap temporal/espacial apenas sob pressupostos explícitos. 09: lote por resposta com diagnóstico próprio, alinhamento de unidades e multiplicidade entre respostas separada. 10: vignettes PT/EN e testes de equivalência e regressão visual.

Comparar estruturas de covariância com as mesmas observações, resposta, família/link, pesos, offsets, critérios de verossimilhança e efeitos fixos; ML ao comparar efeitos fixos, REML quando apropriado para covariâncias Gaussianas com efeitos fixos idênticos. Comparações entre motores exigem compatibilidade de constantes da verossimilhança e aproximações. LRT somente para modelos aninhados válidos, com fronteira tratada; AIC/BIC e validação fora de amostra por blocos, tempo ou espaço quando objetivo preditivo, sem selecionar só pelo menor P ou ignorar convergência. Nenhum modelo será simplificado ou escolhido silenciosamente.

### Simulações adicionais

Preservar SIM01-SIM12; reservar SIM13-SIM24 como cenários novos, sem alterar os identificadores originais. Cada cenário deve registrar execução, semente, versão/commit, parâmetros verdadeiros, número de réplicas, falhas e logs. Em cada cenário relevante: viés/RMSE, cobertura, erro tipo I, potência, FWER/FDR por família, MCSE, não convergência e singularidade; parâmetros de covariância também avaliados. Pré-especificar critérios e número de réplicas; não confundir smoke tests com validação.

| ID | Cenário |
|---|---|
| SIM13 | Repetição temporal simples AR1 em DBC |
| SIM14 | CAR1/OU em visitas irregulares e dados ausentes |
| SIM15 | CS/CSH, ARH1, DIAG e heterogeneidade combinada |
| SIM16 | Toeplitz e UN com poucos blocos, incluindo fronteira |
| SIM17 | Grade espacial AR1 × AR1 e comparação com IID |
| SIM18 | Coordenadas irregulares, exponencial/Matérn, nugget e anisotropia quando suportada |
| SIM19 | Tempo × profundidade separável e grade incompleta |
| SIM20 | Tempo × linha × coluna separável, parcelas subdivididas |
| SIM21 | Ano × ciclo × época: dependência aninhada e cruzada |
| SIM22 | GLMM de contagem com componente temporal/espacial latente e dispersão |
| SIM23 | Violação de separabilidade, confundimento e testes negativos de capacidade |
| SIM24 | Inferência/CLD, cobertura bootstrap e FDR em medidas repetidas multidimensionais |

### Referências técnicas verificadas para a ampliação

Consultadas em 13/12/2026. A documentação confirma recursos candidatos, não funcionamento integrado ao mixedFlowR.

- glmmTMB, Covariance structures: https://glmmtmb.github.io/glmmTMB/articles/covstruct.html
- glmmTMB, referência de ajuste e dispformula: https://glmmtmb.github.io/glmmTMB/reference/glmmTMB.html
- nlme, classes de correlação: https://stat.ethz.ch/R-manual/R-patched/RHOME/library/nlme/html/corClasses.html
- nlme, funções de variância: https://stat.ethz.ch/R-manual/R-patched/library/nlme/html/varClasses.html
- sommer, manual oficial (vsm, mmes e estruturas espaciais): https://cran.r-project.org/web/packages/sommer/refman/sommer.html
- sommer, página oficial (versão observada 4.5.32): https://cran.r-project.org/web/packages/sommer/index.html
- sommer, vignette espacial: https://cran.r-project.org/web/packages/sommer/vignettes/sommer.spatial.html

## Gates de aprovação

G01 snapshot íntegro; G02 parse; G03 API e documentação; G04 dependências e ABI; G05 delineamento e unidades; G06 equivalência numérica; G07 diagnóstico e singularidade; G08 estimabilidade e escalas; G09 multiplicidade e CLD; G10 componentes e fronteira; G11 reamostragem e RNG; G12 simulação e Monte Carlo; G13 visual/exportação; G14 R CMD check e documentação; G15 Bayes/Stan; G16 artefato de release. Não inferir aprovação a partir da ausência de erros em uma execução parcial.

G17 chaves, unidades e hierarquia multidimensional; G18 fidelidade da estrutura G/R/V e equivalência numérica com motor nativo; G19 identificabilidade, ordem, distâncias, lacunas e positividade; G20 inferência e reamostragem preservando dependência; G21 simulações SIM13-SIM24, diagnósticos e documentação. Todos pendentes até validação efetiva em R.

## Contratos científicos

A=minúsculas dentro de B×C; B=maiúsculas dentro de A×C; C=gregas dentro de A×B. Células não estimáveis sem letra. Não rejeição não é equivalência. Para cada contraste guardar família, ajuste, alfa, estimando, escala do teste, df, método e estratos relevantes. Comparações cruzando estratos não têm um único erro clássico em geral; usar covariância do modelo e df específico ao contraste, nunca copiar df do omnibus. CLD para comparações todas contra todas; Dunnett/planejados devem ser tabelas ou forests, não forçar CLD. FDR BH/BY em famílias declaradas; FDR não é FWER. Em GLMM log/ logit, exp(beta) pode ser razão, não média na resposta.

Bootstrap deve separar refits com não convergência, singularidade e falha; manter denominador total e condicional, não excluir silenciosamente. Simulação sob nulo completo e parcial: FWER para pares, FDR = média V/max(R,1); cobertura, viés, RMSE, MCSE e proporção de falhas com critérios definidos antes da execução. SIM01-12 atuais são somente parcialmente implementados; acrescentar teste nulo para letras e FDR e alternativas para potência.

## Reforço transversal contra pseudorrepetição

- 01B: declaração por tratamento, IDs compostos, contagem de unidades observadas, chaves de medição e bloqueio optativo. 01C/01D: comparar amostra utilizada, estruturas de erro e proveniência.
- 03G-03N: distinguir unidade de randomização, amostragem, subamostragem técnica, medidas repetidas e dependência espacial. Testar confundimento e cobertura de agrupamentos, incluindo tratamentos dentro de unidades.
- 04-05: famílias de contrastes e graus de liberdade devem respeitar estratos; não usar linhas como replicações independentes. 08-09: reamostrar unidades compatíveis com estimando, preservando dependência e famílias entre respostas.
- SIM25: uma parcela por tratamento com muitas subamostras; detectar ausência de replicação, sem estimar erro tipo I como se houvesse randomização válida. SIM26: parcelas subdivididas e medidas repetidas duplas/triplas, comparar erro tipo I da análise correta e análise ingênua. SIM27: amostras destrutivas e subamostragem técnica, com IDs locais repetidos em blocos. SIM28: confundimento tratamento/local e dependência espacial com baixa replicação. Cenários planejados, não implementados.
- G22: rastreabilidade da unidade de randomização por estimando, não inflação de replicação, amostra efetiva, estruturas do modelo e reamostragem. Aprovação condicionada aos testes negativos e simulações no PC local.

Por instrução do usuário, todas as execuções em R, incluindo parse, R CMD check e simulações, serão concentradas na etapa final no PC local. Auditorias estáticas permanecem permitidas durante o desenvolvimento.


## Complemento 01C

Auditoria da amostra efetiva, comparabilidade de verossimilhança e testes de efeitos fixos aninhados implementados como candidatos. A comparação entre famílias, motores e modelos não lineares exige adaptadores adicionais. Gate local inclui equivalência com o motor, perda de replicação após exclusão e alinhamento dos clusters. 01D permanece pendente.


## Complemento 02A

Ver matriz de capacidades e RELATORIO_02A.md. Adicionar mmrm como candidato de avaliação, não como dependência obrigatória. Revisar G/R/V, escala, identificação de campos e estratos antes de autorizar inferência.

## Complemento 02B

Aplicar os 17 requisitos de `audit/method_requirements_02B.csv` às subfases indicadas. O número de cenários (28) e gates planejados (22) permanece inalterado. Nenhum critério estatístico de aprovação foi executado.

## Complemento 03L a 03N

Rotas triplas, diagnóstico e comparação restrita e 15 cenários candidatos acrescentados. SIM24 e oito cenários históricos seguem sem implementação. Todos os 28 cenários permanecem sem execução atual. Os cenários implementados parcialmente não equivalem à cobertura completa do plano. A inferência estrita sommer permanece bloqueada.

## Complemento 06C a 06E

Forest auditado para cinco componentes; comparação de IC analítico e bootstrap candidata para efeitos fixos lme4. Variâncias sem IC analítico, BLUPs condicionais e contrastes/EMMs analíticos até etapa 08. Exportação física e testes vdiffr escritos; snapshots não aprovados.

## Complemento 09D, 10A e 10B

Executor consolidado com 28 rotas candidatas, 25 estocásticas e três determinísticas, sem execução. A cobertura dos objetivos de cada cenário é parcial; consultar `audit/simulation_scope_10A.csv`. Novos testes diferenciais e scripts locais de análise em lote, sumarização Monte Carlo e triagem estatística. Mantidos 22 gates, todos pendentes de comprovação em R. Os contratos numéricos não são aprovados por inspeção estática. Ver `audit/RELATORIO_09D_10AB.md`.


## Complemento 10C

Consolidação documental candidata, com 30 fontes de vinhetas e 80 tópicos de API. A regeneração roxygen2, a compilação das vinhetas, a construção pkgdown e a inspeção visual permanecem pendentes no PC local. Consultar `audit/VALIDACAO_DOCUMENTACAO_10C.md`. Nenhuma mudança inferencial.

## Complemento 10E

Executor integrado local, matriz G01-G22, perfis piloto e confirmatório, rastreabilidade de evidências e tratamento de bloqueios. Ver `audit/VALIDACAO_INTEGRADA_10E.md`. Não promover por sucesso operacional; corrigir lacunas das simulações e conferir pseudorrepetição antes de certificar G22. A etapa 10F deverá consolidar o candidato e a promoção condicionada.

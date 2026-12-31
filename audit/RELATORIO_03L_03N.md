# mixedFlowR 0.1.0.9021

Base 0.1.0.9018. Desenvolvimento candidato, não executado em R.

## 03L Medidas repetidas triplas

A API existente mixed_spatiotemporal recebe third_axis como argumento opcional após os anteriores. Exige second_axis, três estruturas explícitas, pareamento único por bloco de covariância e coordenadas, e randomização por fator. O mesmo preparador atende dois ou três eixos, preservando os auxiliares internos de dois eixos. A rota gaussiana usa sommer 4.5.32 com REML exato explicitamente declarado e um único termo residual vsm com fatores de forma e ism(chave). As opções anteriores foram mantidas. A API não presume que tempo, profundidade e posição sejam fatores independentes de tratamento. A subparcela pode ser o bloco de covariância, sem exigir intercepto adicional se a dependência residual representa sua partição; estratos de randomização de ordem superior continuam obrigatórios. Não há ajuste silencioso de um modelo alternativo.

A pré-triagem registra níveis por eixo, número aproximado de parâmetros de forma, fatias com suporte e dimensão da grade. Bloqueia número de parâmetros superior aos graus de liberdade residuais brutos e avisa sobre poucos blocos em relação ao número de parâmetros. Essa contagem não demonstra identificabilidade. A parametrização e a ausência de confundimento na matriz de informação deverão ser verificadas em R. Não se estima anisotropia nem se admite uma rota tripla não gaussiana. A análise de grades incompletas e a permutação de linhas exigem validação numérica. A inferência estrita continua bloqueada enquanto o pareamento e a partição efetivos do sommer não estiverem verificados.

## 03M Diagnóstico e comparação

mixed_diagnose(covariance=TRUE) recebe max_dim e oferece diagnósticos nativos. No sommer, covmatrix_mmes fornece a matriz no espaço de coordenadas do termo residual, não a matriz marginal V das observações. Os erros padrão delta são solicitados separadamente, com erro explícito se indisponíveis. São registrados autovalores, condicionamento, proximidade da fronteira (tolerância relativa 1e-8), omissões nativas, parâmetros e convergência quando representada por flag lógica. No nlme de um único nível de agrupamento, getVarCov(type="conditional") oferece blocos condicionais, preservando a distinção entre G e R. ACF de resíduos normalizados é solicitada somente para lags regulares e ordenados; para estruturas espaciais, utiliza-se Variogram. Falhas e limitações de dimensão são explícitas. Diagnósticos para múltiplos níveis nlme e GLMM estruturado, IC de covariâncias na fronteira e inferência por EMM no sommer permanecem pendentes.

mixed_compare(method="covariance-information") compara apenas modelos nlme com amostras, efeitos fixos, método de verossimilhança e especificação dos efeitos aleatórios compatíveis. Retorna AIC, BIC e diferenças, não valores P nem seleção automática. Convergência desconhecida continua desconhecida. Os testes LRT para estruturas de covariância continuam bloqueados; não se atribui distribuição qui-quadrado indiscriminadamente. AIC/BIC para sommer permanece sem rota comparativa certificada. Os métodos de comparação de efeitos fixos existentes foram preservados.

## 03N Simulações e documentação

Foram acrescentados 12 cenários estocásticos candidatos (SIM13 a SIM23 e SIM26) e três verificações determinísticas (SIM25, SIM27 e SIM28). Cada método/configuração estocástica registra tentativas, estimativas, intervalos, rejeição, erros, avisos, convergência, singularidade e fronteira quando disponíveis. A comparação correta versus ingênua em SIM21 e SIM26 é intencional, somente para estudar pseudorrepetição. O denominador inclui tentativas planejadas e a sensibilidade conservadora trata falhas de inferência ou convergência desconhecida como falhas. As rotas do nlme não afirmam convergência somente pelo retorno de um objeto. Em SIM19, SIM20 e SIM23 a recuperação inicial usa RMSE dos autovalores, não uma validação elemento a elemento do pareamento. SIM22 utiliza dependência latente aditiva temporal e espacial, não um GLMM com matriz residual separável. SIM17 testa dependência espacial exponencial, mas a comparação AR1 x AR1 versus IID ainda precisa ser implementada. SIM15, SIM18, SIM19, SIM21, SIM23, SIM26 e SIM27 cobrem subconjuntos do plano, não sua totalidade. SIM24 depende de CLD, FDR e bootstrap posteriores; oito cenários históricos SIM01-12 permanecem sem implementação e os quatro existentes são parciais. O runner local registra UUID, versão, hash, commit de origem, logs, código de retorno e hashes dos resultados. Nenhuma execução foi realizada. A saída não aprova gates automaticamente. O default de 5000 réplicas por configuração é uma escolha provisória do contrato 02C; os cenários determinísticos usam uma verificação por fixture.

Foram preparados cinco blocos de testes de regressão em R e uma vinheta bilíngue com exemplos não executados. O Rd foi atualizado manualmente, sujeito à regeneração roxygen. A validação local deverá comparar matrizes com a implementação nativa e com produtos de Kronecker de parâmetros conhecidos, verificar ordem, amostra, perda de níveis, fronteiras, independência, calibração com poucos blocos e resultados de testes. Não se atribui aprovação científica à inspeção estática. Sem publicação ou promoção de release.

## Referências técnicas verificadas em 13/12/2026

- sommer 4.5.32, mmes: https://covaruber.github.io/sommer/reference/mmes.html
- sommer 4.5.32, covmatrix_mmes: https://covaruber.github.io/sommer/reference/covmatrix_mmes.html
- sommer, vsm: https://covaruber.github.io/sommer/reference/vsm.html
- sommer, estruturas de covariância: https://covaruber.github.io/sommer/articles/sommer.covariance.structures.html
- nlme, getVarCov: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/getVarCov.html
- nlme, ACF: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/ACF.html
- nlme, Variogram.lme: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/Variogram.lme.html

Próximas subfases 04A a 04C, desdobramentos, alfabetos de letras e famílias de comparações; 04D revisão e integração inferencial.

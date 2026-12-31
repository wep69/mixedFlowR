# mixedFlowR 0.1.0.9024

## Desenvolvimento candidato 04A a 04C

- 04A: efeitos simples explicitamente declarados em `mixed_cld(factors=...)`, usando uma grade emmeans e uma família por combinação dos demais fatores. Não há seleção automática por ANOVA. Células vazias, médias ou contrastes não estimáveis e menos de duas unidades declaradas por nível impedem as letras naquela família. Um nível inteiramente ausente interrompe a rota. São mantidos os resultados das famílias completas quando o delineamento global passa a triagem.
- 04B: três alfabetos independentes, minúsculas, maiúsculas e gregas. A atribuição segue a ordem de `factors`; o ordenamento de apresentação usa a média na escala do link. Rótulos com sufixo numérico expandem os alfabetos. A matriz lógica de decisões é delegada ao multcompView e a incidência resultante é verificada par a par. As letras expressam não rejeição, nunca equivalência.
- 04C: tabelas de famílias e contrastes com identificador, fator, níveis, p bruto/ajustado, df efetivo, unidade declarada, número de testes e alertas. Ajuste dentro de cada família: Tukey, Sidak, Holm, Bonferroni, nenhum. Tukey usa o backend; os demais seguem a família completa explícita. Não há ajuste global entre famílias. Os ICs das médias são pontuais, não simultâneos. O limite de cinco unidades/df é alerta heurístico, não garantia. Satterthwaite e Kenward-Roger são rotas lmer; containment é a rota finita nlme; GLMM usa rota assintótica. A escolha finita é confrontada com a anotação da grade e os df efetivos. Sem confirmação, não há letras. Escala de exibição separada da escala de teste; diferença na resposta via regrid restrita à rota assintótica. Para glmmTMB, somente componente condicional, não média incluindo zeros estruturais.

## Segurança e limites

A rota nova exige linhas efetivamente utilizadas e unidades declaradas. O modo warn permite produzir um diagnóstico, mas não concede letras quando a auditoria global encontra risco. A rota antiga é mantida; ela não oferece as garantias do modo fatorial. Os estratos e df são reportados conforme o ajuste, e não se atribui um quadrado médio clássico a um contraste misto sem justificativa. A independência real depende da randomização e da adequação da covariância. Os contrastes em modelos de parcelas em faixas e medidas repetidas são condicionados à declaração correta e aos adaptadores de agrupamento; não certificados. A auditoria de agrupamentos glmmTMB e a inferência sommer continuam limitadas. A comparação exata dos estilos dos pacotes irmãos não foi realizada nesta subfase; foi adotada a convenção anteriormente estabelecida no plano. Não foram executados testes, simulações, parse R ou R CMD check. A documentação Rd foi sincronizada manualmente e deverá ser regenerada no PC local.

Seis blocos de testes candidatos incluem equivalência com emmeans, incidência de letras, células vazias, GLMM Poisson, argumentos incompatíveis e alfabetos extensos. SIM24 e a avaliação de controle de erro tipo I, FWER e FDR continuam pendentes. Próxima subfase 04D: documentação didática, casos de desbalanceamento, medidas repetidas e validação das famílias; seguida da etapa 05 de multiplicidade.

## Documentação oficial consultada em 2026-12-13

- emmeans: https://rvlenth.github.io/emmeans/reference/contrast.html (coeficientes e famílias)
- emmeans: https://rvlenth.github.io/emmeans/reference/rbind.emmGrid.html (subconjuntos)
- emmeans: https://rvlenth.github.io/emmeans/reference/CLD.emmGrid.html (interpretação)
- emmeans: https://rvlenth.github.io/emmeans/articles/models.html (df por motor)
- emmeans: https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html (escalas e ajustes)
- multcompView: https://cran.r-project.org/web/packages/multcompView/refman/multcompView.html (matriz lógica)
- glmmTMB: https://glmmtmb.github.io/glmmTMB/reference/downstream_methods.html (componentes)

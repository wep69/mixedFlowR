# Relatório das subfases 05C, 06A e 06B

Versão 0.1.0.9030. Base: ZIP 0.1.0.9027. Data: 13/12/2026.

## 05C

BH e BY nas famílias auditadas de contrastes e CLD, com ajuste explícito via stats::p.adjust. `family_scope="pooled"` permite BH, BY, Holm e Bonferroni sobre todos os P brutos de todas as fatias de um fator focal. A coluna p_within é descritiva no modo pooled, não é entrada do ajuste conjunto. A família incompleta interrompe a rota de contrastes auditados. FDR não equivale a FWER. BH depende de independência ou condições de dependência positiva; BY permite dependência arbitrária para P válidos. ICs pontuais para BH/BY e para o modo pooled; não são dualidade de testes ajustados. Letras BH/BY restritas a famílias por fatia; não há CLD pooled ou ajuste entre respostas nesta fase. Nenhuma seleção por P.

## 06A e 06B

`mixed_plot` recebe `type="main"` ou `"factorial"`. As médias e letras são obtidas da rota auditada mixed_cld, não de testes sobre os registros gráficos. Estimativas e ICs pontuais, sobreposição de registros efetivamente analisados, quatro geometrias (point, bar, boxplot, violin), painéis por fatores restantes, três alfabetos em ordem declarada, texto PT/EN. Paleta azul/cinza com distinção de formas, sem depender apenas da cor. Pseudorrepetição: pontos brutos não equivalem a unidades independentes; as contagens e famílias permanecem disponíveis no atributo mixedflow_plot_audit. Não se agrega subamostragem automaticamente. Bloqueios de escala, resposta agregada/transformada, offsets não nulos e densidades sem variação. Barras somente na escala da resposta; analista deve julgar se zero é cientificamente significativo. Efeito marginal pode ocultar interação; desdobramento é escolha explícita. Letras retidas aparecem como n/d; células sem IC finito não recebem estimativa desenhada. A ordem de painéis não altera alfabetos. Exportação usa a rota ggsave já existente.

## Validação e limitações

Cinco novos blocos de teste testthat (ajuste bruto, família pooled, CLD BY, gráficos e escala Poisson). Testes não executados, assim como renderização, testes visuais e certificação estatística. SIM24 e controle de FDR por simulação ainda pendentes. API original preservada, documentação Rd sincronizada manualmente; regenerar roxygen localmente. Não foram conferidos os estilos dos pacotes irmãos nesta execução. Inferência e overlay restritos aos adaptadores existentes; não foram acrescentadas novas rotas sommer. Não houve execução de agentes independentes nem dos skills científicos personalizados. A auditoria estática e a revisão documental foram feitas diretamente. Consulte STATIC_VALIDATION.json e audit/static_additional_05C_06AB.json para verificações efetivas.

## Fontes oficiais consultadas

- https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html
- https://ggplot2.tidyverse.org/reference/geom_boxplot.html
- https://ggplot2.tidyverse.org/reference/geom_violin.html

## Próximas subfases

06C: forest plots de efeitos fixos, variâncias, BLUPs, contrastes e EMMs.
06D: comparação de intervalos analíticos e bootstrap, organização de painéis.
06E: exportação, acessibilidade e testes visuais.

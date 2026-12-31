# mixedFlowR 0.1.0.9027

## 04D, 05A e 05B

04D: vinheta bilíngue e triagem de pareamento de sujeitos. As chaves globais de unidade evitam colisões quando o mesmo código numérico local representa sujeitos diferentes em duas células. Para efeitos repetidos, cada contraste deve ter pelo menos dois sujeitos comuns entre todos os níveis com coeficiente diferente de zero. Esta é uma regra conservadora de suporte, não uma condição universal de validade sob MAR. Letras são suprimidas na família afetada; a rota auditada de contrastes interrompe a operação quando uma família falha. Estratos de faixas e de covariâncias multidimensionais ainda exigem validação específica. Nenhum teste em R executado.

05A: modo explícito `mixed_contrasts(factor=..., by=...)`, com uma família por combinação dos fatores condicionantes, até três fatores totais. Tukey apenas para todos os pares; controle único indicado pelo rótulo. Dunnett por mvt (padrão), com covariância estimada e aproximações do motor; dunnettx é alternativa aproximada baseada em correlação 0,5. Bonferroni, Holm, Sidak e nenhum ajuste também disponíveis. O backend é confrontado com os coeficientes solicitados e os metadados de ajuste. Família de um único teste não requer ajuste. IC pontual para Holm, Sidak e nenhum; IC simultâneo delegado ao backend para Tukey, mvt, dunnettx e Bonferroni. O IC de Holm ou Sidak não deve ser usado para inferir decisões ajustadas. Nenhum ajuste entre famílias nesta etapa. Modo assintótico para GLMM, Satterthwaite/Kenward-Roger em lmer elegível e containment em lme, de acordo com os adaptadores anteriores. Não há certificação de convergência do nlme nesta etapa. A estrutura de randomização não é alterada.

05B: lista nomeada de vetores de coeficientes com nomes de todos os níveis, soma zero e pelo menos um coeficiente não nulo. Alinhamento pelo rótulo, não pela ordem de entrada; matriz e posto dos coeficientes, ortogonalidade euclidiana, maior correlação absoluta estimada e matriz de covariância dos contrastes. Holm como padrão, inclusive quando ortogonais; Bonferroni explícito ou demais ajustes coerentes. Sem ajuste exige escolha explícita e gera alerta. Não se afirma independência com base em ortogonalidade. Ortogonalidade ponderada por delineamento não é inferida. O modo legado preserva o retorno emmGrid; quando o ajuste é omitido, listas passam a Holm e comparações com controle a dunnettx, com aviso. Outros métodos textuais não pareados passam a Holm com aviso quando o ajuste é omitido. Tukey incompatível é bloqueado para listas e métodos textuais não pareados. A chamada legada não oferece as garantias do modo auditado; esses casos devem migrar para a nova interface.

Sete blocos de testes candidatos, incluindo equivalência nativa, contrastes não ortogonais, Dunnett, pareamento e células vazias. A documentação Rd foi atualizada manualmente; regenerar via roxygen2 localmente. BH/BY e ajuste explícito entre famílias são próximos itens (05C). O caso SIM24 ainda não está implementado por completo. Os adaptadores glmmTMB/sommer e as comparações em faixas e grades multidimensionais permanecem condicionados à certificação. Não foram executados R, R CMD check, testes, vignettes ou simulações. Nenhuma publicação.

## Fontes oficiais consultadas

- https://rvlenth.github.io/emmeans/reference/contrast.html
- https://rvlenth.github.io/emmeans/reference/emmc-functions.html
- https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html
- https://rvlenth.github.io/emmeans/articles/FAQs.html

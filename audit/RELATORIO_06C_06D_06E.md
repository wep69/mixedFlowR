# Relatório das subfases 06C, 06D e 06E

Versão candidata 0.1.0.9033. Base 0.1.0.9030, sem alteração das exportações públicas.

## Entregas

- Forests de efeitos fixos, variâncias e componentes de covariância, efeitos aleatórios condicionais, contrastes e médias marginais. Rótulos, ordenação, agrupamento e escala configuráveis. As tabelas de origem permanecem no atributo de auditoria.
- Comparação de Wald, perfil e bootstrap paramétrico de efeitos fixos nos modelos lme4 elegíveis. Painéis com escala horizontal comum ou sobreposição de símbolos. Chaves e estimandos coincidentes são exigidos. Os intervalos ausentes ficam sem barras; valores não finitos bloqueiam o gráfico.
- BLUPs preservam todos os agrupamentos e termos disponíveis, com intervalos condicionais pontuais. Variâncias permitem pontos ou percentis bootstrap quando o motor suporta; não há IC analítico inventado. Contrastes e EMMs têm IC analíticos; EMMs exigem famílias elegíveis na auditoria fatorial. Bootstrap desses componentes segue para etapa 08.
- Exportação PDF, SVG, PNG e TIFF, dimensões em in/cm/mm, 600 dpi por padrão para raster; TIFF LZW, PDF Cairo se disponível e SVG via svglite. Paleta com formas distintas e textos PT/EN. Funções legadas fixed/random foram mantidas para compatibilidade; recomenda-se forest para inferência auditada.
- Seis blocos de testes candidatos, incluindo três expectativas vdiffr. A primeira geração de snapshots requer inspeção humana. Vinheta e exemplos não executados. Identidade exata dos pacotes irmãos não foi verificada contra seus arquivos nesta etapa.

## Segurança científica

O modo estrito exige a auditoria anterior da randomização; não certifica a independência por si só. A escala logarítmica não é permitida com zero ou valores negativos. O gráfico não interpreta IC pontual como decisão ajustada. IC condicional de efeito aleatório não representa a incerteza completa da predição. Não há comparação entre modelos distintos por simples pareamento de rótulos. Não se compara unidades diferentes apenas por estarem na mesma figura.

## Evidências e limitações

Documentação consultada: https://ggplot2.tidyverse.org/reference/ggsave.html ; https://rvlenth.github.io/emmeans/reference/summary.emmGrid.html ; https://vdiffr.r-lib.org/reference/expect_doppelganger.html . Consultadas em 13/12/2026. A auditoria estática é lexical/estrutural, não substitui parse R ou validação gráfica. Nenhuma execução em R, exportação gráfica, simulação ou aprovação visual ocorreu. A revisão de roxygen2 e os testes completos ficam reservados ao PC local. Nenhuma publicação foi realizada.

# Relatório das subfases 07A, 07B e 07C

Versão candidata 0.1.0.9036, base 0.1.0.9033. A API pública é preservada; os novos argumentos são nomeados após `...`.

## Implementações

07A. `mixed_table()` recebe componentes factorial, contrasts e publication. O último aceita lista nomeada de tabelas fatoriais completas, com um a três fatores na mesma ordem de alfabetos. As chaves são alinhadas por níveis, não pela posição da linha. As visualizações longa e larga preservam estimativas, SE, GL, limites, letras, famílias, contagens e metadados inferenciais. Células ausentes no formato largo são identificadas por grid_present. Tabelas originais e metadados permanecem em atributos. Não se combinam testes entre respostas. A seleção explícita de colunas exige as chaves; a tabela completa é preservada no atributo full_table.

07B. Exportação .docx com officer e flextable; orientação paisagem para 8 a 12 colunas, limite explícito de 12. Exportação .xlsx com openxlsx, resultados numéricos, notas, índice e tabelas de origem, famílias, contrastes, médias link e metadados quando disponíveis. Células numéricas não finitas ficam em branco e são registradas em CellStates. Excel não preserva precisão além de cerca de 15 dígitos significativos. Sem sobrescrita implícita. Nenhuma exportação real ocorreu neste ambiente.

07C. Notas bilíngues sobre modelo, motor, graus de liberdade, nível de IC, escala, alfa, ajustes, ponderação, famílias, número de réplicas e falhas quando identificados nos metadados. Não inferir método de graus de liberdade a partir dos valores de P. Tabelas de origem sem fórmula explícita são sinalizadas. Notas visíveis em captions de Markdown, HTML e LaTeX (estes dois requerem knitr >= 1.52 para escape seguro), rodapés editáveis do Word e aba Notes do Excel. Pequenos valores de P não são arredondados para zero na apresentação. A tabela numérica permanece autoritativa. O padrão de idioma para componentes e formatos novos é PT; formatos antigos preservam o padrão none. Estilo booktabs no Word, sujeito à revisão visual. O Word não inclui toda a trilha de auditoria; use Excel ou objeto R para isso.

## Limitações

O código é candidato, sem execução em R. O formato publication não ajusta modelos em lote nem aplica FDR entre respostas (etapa 09). Apenas tabelas fatoriais completas são aceitas como entrada de consolidação. A verificação dos metadados não certifica ausência de pseudorrepetição. Notas HTML e LaTeX são legendas estendidas, não rodapés tipográficos independentes. O limite de 12 colunas não garante legibilidade em todos os casos; a inspeção editorial no PC é indispensável. Não houve acesso aos estilos exatos dos pacotes irmãos. A documentação Rd foi sincronizada manualmente; regenerar via roxygen2 localmente. Testes de regressão foram escritos, não executados. Nenhuma publicação.

## Documentação oficial consultada em 13/12/2026

- https://davidgohel.github.io/flextable/reference/body_add_flextable.html
- https://davidgohel.github.io/flextable/reference/add_footer_lines.html
- https://davidgohel.github.io/officer/reference/body_set_default_section.html
- https://ycphs.github.io/openxlsx/reference/writeData.html
- https://ycphs.github.io/openxlsx/reference/saveWorkbook.html
- https://pkg.yihui.org/knitr/news (versão 1.52, escape de legendas)

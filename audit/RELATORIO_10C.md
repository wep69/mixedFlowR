# Relatório da subfase 10C

Versão 0.1.0.9049. Base de trabalho `mixedFlowR_0.1.0.9048_09D-10B.zip`. Data 13/12/2026.

## Resultados

- Índice pkgdown corrigido para incluir as sete vinhetas v21 a v27 que estavam ausentes. Inclui a nova v29, guia bilíngue de análise auditada e validação local. Os 80 tópicos públicos e o tópico do pacote estão listados uma única vez.
- Oito títulos de vinhetas e respectivos VignetteIndexEntry foram corrigidos para não conter dois pontos. Títulos dos blocos pkgdown e da citação do pacote foram harmonizados. A versão declarada em DESCRIPTION, NEWS, CFF e build_state foi atualizada.
- Catálogo v20 corrigido nos exemplos de análise em lote. Antes, os tópicos mixed_batch_table e mixed_batch_plot continham somente três comentários no catálogo; no Rd e roxygen dependiam de um objeto b não criado no próprio exemplo. Agora os três tópicos usam uma preparação autocontida de dados simulados em parcelas subdivididas, com unidade de randomização explícita. A vinheta v28 utiliza a mesma preparação. As 240 marcações de exemplos foram contadas, não executadas.
- O script `tools/audit_documentation.py` comparou textualmente os argumentos e defaults das 80 assinaturas com os Rd, os nomes de parâmetros documentados no roxygen/Rd e os índices. Os dez controles documentais passaram. A comparação é lexical, não parse de R nem revisão semântica integral dos exemplos.
- A auditoria original executou 15 controles estáticos com aprovação, com dois controles indisponíveis por ausência de R/Rscript. A comparação das linhas não comentadas de todos os arquivos R/ e do NAMESPACE com a versão 0.1.0.9048 confirmou que não houve alteração no código de estimação ou na API. Os scripts de desenvolvimento foram ampliados.
- `tools/regenerate_docs.R` passa a fazer backup e retirar somente os três snapshots Rd explicitamente manuais antes de regenerar, para evitar a recusa do roxygen2 em sobrescrever documentos manuais. Verifica a preservação dos exports. Execute em cópia descartável. `tools/validate_documentation.R` foi preparado para parse dos Rd regenerados e construção do site. `tools/validate_local.R` usa a rotina compartilhada.

## Requisitos científicos preservados

A nova vinheta consolida a prevenção de pseudorrepetição, identificação de unidades experimentais e medidas repetidas, distinção entre covariância residual e efeitos aleatórios estruturados, interpretação de letras, famílias de multiplicidade e incerteza. O código estatístico não foi modificado. Permanecem 28 rotas candidatas de simulação e 22 gates planejados.

## Documentação consultada

- https://roxygen2.r-lib.org/reference/roxygenize.html
- https://pkgdown.r-lib.org/reference/build_articles.html
- https://pkgdown.r-lib.org/reference/build_reference.html
- https://pkgdown.r-lib.org/reference/build_site.html

## Pendências e decisões

R indisponível por instrução do usuário. Manuais Rd permanecem snapshots; não houve regeneração com roxygen2. Não foram compiladas vinhetas, construído o site, executados exemplos, nem aprovadas visualmente figuras ou tabelas. As vinhetas v21 a v29 incluem conteúdo bilíngue; as 21 vinhetas anteriores continuam majoritariamente em inglês, sem tradução integral nesta subfase. A semântica dos 240 exemplos e referências históricas não foi revalidada. Nenhum gate científico foi aprovado. As rotinas de validação documental exigem R, dependências e Pandoc localmente. O site não foi publicado. A próxima subfase é 10D, dependências opcionais, compatibilidade de motores e auditoria final da API.

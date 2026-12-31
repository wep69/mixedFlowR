# Verificação de referências

Data da consulta: 13/12/2026. O arquivo audit/package_versions_verified.csv registra 21 índices oficiais observados, com versão e URL. O STATE_OF_THE_ART.md registra implicações e links primários de três linhas de pesquisa e documentação metodológica. A versão mais recente observada não constitui dependência mínima nem requisito automático.

A tabela original inst/metadata/reference_verification.csv foi preservada como histórico; o estado verified ali é alegação do ciclo anterior e não uma nova confirmação. A pesquisa atual não constitui revisão sistemática. A comunicação de BLUPs e referências recentes específicas de agronomia necessitam ampliação.

## Complemento 02A

Consulta de 13/12/2026: 20 páginas oficiais HTML registradas em `audit/official_capability_sources_02A.csv`. A lista de versões agora inclui mmrm 0.3.19 (22 pacotes no total); as demais versões são observações históricas da etapa 01A, não reconfirmações integrais. A documentação consultada pode corresponder a desenvolvimento ou versão distinta da instalada. Nenhuma compatibilidade foi validada em R.

## Complemento 02B

Catálogo de 20 fontes em `audit/scientific_evidence_02B.csv`, consultadas em 13/12/2026. São 16 artigos (15 DOI registrados e um PMID/PMCID sem DOI registrado) e quatro fontes de documentação. O ano de Loy e Korobova é 2022 conforme citação editorial, apesar do identificador RJ-2023-015. A verificação registra extensão de leitura (resumo, seção ou texto HTML), não dupla checagem independente de todos os metadados.

## Complemento 03A e 03B

Documentação oficial consultada em 13/12/2026 e registrada em audit/RELATORIO_03A_03B.md. Capacidades documentadas não equivalem a validação local.

## Subfases 03C a 03E

Verificação documental das APIs `RLRsim::exactRLRT`, `lme4::ranef` e `glmmTMB::ranef` em 13/12/2026. Fontes oficiais e restrições registradas em `audit/RELATORIO_03C_03E.md`. A equivalência de execução permanece pendente.


## Verificação técnica 03I a 03K

Em 13/12/2026 foram consultados os manuais HTML oficiais de `nlme`, `glmmTMB` e `sommer` (links em audit/RELATORIO_03I_03K.md). As capacidades foram verificadas documentalmente, sem certificação da integração em R.

## Complemento 03L a 03N

Fontes oficiais consultadas em 13/12/2026 para mmes, vsm, covmatrix_mmes, getVarCov, ACF e Variogram.lme, registradas com URLs em audit/RELATORIO_03L_03N.md. As referências confirmam APIs documentadas, não a execução local nem a equivalência numérica.

## Factorial inference 04A to 04C

Official sources and methodological decisions recorded in `audit/RELATORIO_04A_04C.md`. R validation deferred.

## Complemento 05C a 06B

Consulta documental de 13/12/2026: R stats p.adjust, ggplot2 geom_boxplot e geom_violin, links em audit/RELATORIO_05C_06AB.md. Nenhuma execução em R ou verificação visual.

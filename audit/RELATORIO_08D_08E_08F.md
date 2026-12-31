# Relatório das subfases 08D, 08E e 08F

Versão 0.1.0.9042. Desenvolvimento candidato. Sem execução em R, conforme orientação de validação única ao final da sequência.

## 08D

- Bootstrap de erro de predição dos BLUPs, limitado a lme4 gaussiano sem pesos, com interceptos aleatórios independentes. Simula efeitos latentes e resposta; reajusta a estrutura original e usa quantis do erro predito menos verdade simulada. Intervalos pontuais, cobertura sob o modelo e não condicionada ao efeito latente observado.
- Estabilidade de letras por frequência de rejeição ajustada e concordância com a decisão original, com erro padrão Monte Carlo descritivo. Identificadores invariantes à inversão do par. Famílias incompletas ou não verificáveis não geram evidência artificial. Não equivale a controle de erro ou probabilidade de equivalência. Preserva agrupamentos e chaves de randomização; não corrige pseudorrepetição.

## 08E

- Fluxos L'Ecuyer-CMRG por réplica para reprodução independente da ordem de distribuição. Reajuste auditado mantém linhas e estruturas. PSOCK candidato para instalação lme4, com verificação de versões nos workers. Nenhum fallback silencioso. As sementes geram sequências diferentes das versões antigas. Exige validação do script tools/validate_bootstrap_psock.R após instalação.
- glmmTMB mantém rota serial restrita. nlme e sommer continuam bloqueados: não foi implementado adaptador que simule e reajuste fielmente suas covariâncias. Wild e BCa continuam dependentes de confintROB, sem certificação do ledger.

## 08F

- Tabelas de efeitos fixos e covariâncias passam pela rotina auditada com registro de réplicas. Intervalos de médias marginais e contrastes são obtidos reexecutando a mesma definição de estimando por réplica. Comparação por chaves e estimativa original.
- `mixed_table(..., component="intervals", interval_component=...)` e `mixed_plot(...,type="forest")` usam a mesma rotina. Comparação de ICs para fixos, EMMs, contrastes e intervalos condicionais e de erro de predição para BLUPs. Componentes de variância mantêm intervalos bootstrap sem IC analítico fabricado. O ajuste simultâneo de um IC analítico não se transfere ao IC bootstrap pontual.
- Excel inclui ledger e taxas quando disponíveis. Word e figuras aguardam testes de renderização. A rota de gráficos e tabelas usa computação serial; a paralelização é exposta em mixed_boot e mixed_boot_predict.

## Verificações efetivamente realizadas

- Manifesto anterior: 280 hashes conferidos, nenhuma divergência.
- Auditoria estática: 15/15 verificações executáveis aprovadas; parse R e disponibilidade R bloqueados.
- 82 arquivos R conferidos lexicalmente, sem falhas de delimitadores. Não equivale a parse em R.
- NAMESPACE idêntico ao anterior, 77 funções públicas preservadas.
- 7 novos blocos de testes unitários escritos; script PSOCK separado adicionado ao validador final. 28 vinhetas fonte. Nenhum teste R, simulação, instalação, compilação, renderização ou R CMD check executado.

## Limitações e próximos passos

A ampliação de motores nlme e sommer e a cobertura de BLUPs em GLMM, inclinações aleatórias, bootstrap BCa auditado, intervalos simultâneos bootstrap e calibração com poucos blocos permanecem pendentes. Os 28 cenários e 22 gates são planejados, não aprovados. O mínimo de 20 réplicas válidas e a fração configurável de 95% são critérios operacionais, não garantias de precisão. Não há certificação da equivalência serial/PSOCK, das taxas de erro ou da cobertura. 09A, 09B e 09C iniciarão o fluxo de múltiplas respostas.

## Fontes técnicas consultadas

- lme4 bootMer: https://lme4.github.io/lme4/reference/bootMer.html
- R parallel RNG: https://stat.ethz.ch/R-manual/R-devel/library/parallel/help/nextRNGStream.html
- R cluster apply: https://www.stat.ethz.ch/R-manual/R-devel/RHOME/library/parallel/help/parLapply.html
- withr RNG: https://withr.r-lib.org/reference/with_seed.html

# Relatório das subfases 09A, 09B e 09C

Versão candidata 0.1.0.9045. Base 0.1.0.9042, com 288 hashes conferidos.

## 09A

A API `mixed_batch()` conserva a fórmula explicita do lado direito e o delineamento declarado. Ajustes por resposta mantêm o modelo nativo quando disponível, diagnósticos, identificadores de observação, registros de falhas por estágio, convergência, singularidade e contagem de exclusões. As unidades experimentais são auditadas após omissões. Não há seleção automática nem simplificação. Distribuições e métodos inferenciais podem ser declarados por resposta; não se permite alterar por resposta as estruturas aleatórias/covariâncias, pesos ou submodelos comuns. Falha de convergência impede inferência; singularidade e convergência desconhecida são bloqueadas por padrão, com opt-ins explícitos. O modo serial e a rota candidata PSOCK (somente lme4 explícito em pacote instalado) usam fluxos RNG por resposta. Falhas de infraestrutura PSOCK não acionam fallback serial. Os scripts não foram executados em R.

## 09B

`mixed_batch_table()` fornece registro, hipóteses, coeficientes e médias/letras fatoriais, inclusive em formato largo. Respostas indisponíveis permanecem no registro e no índice do Excel; não são preenchidas com resultados fictícios. Uma pasta de trabalho Excel exporta o componente selecionado e fontes por resposta, com registro geral. Para outros componentes, faça exportações separadas. `mixed_batch_plot()` disponibiliza mapas de significância com três estados e painéis forest dos coeficientes na escala do link. Os eixos horizontais são independentes por resposta, não se trata de padronização de tamanhos de efeito. IC são pontuais. Não foram renderizados gráficos nem arquivos Excel.

## 09C

A família é pré-especificada por termo ou global (resposta × termo). Valores brutos de testes omnibus são extraídos por chave exata e ajustados com `stats::p.adjust` via `.mf_pool_p`. BY é padrão conservador para dependência arbitrária entre valores de P válidos, BH depende das condições de dependência e Holm controla FWER. Bonferroni também é disponibilizado. Hipóteses sem valor válido impedem decisões de toda a família, sem reduzir o denominador ou imputar P. Famílias por termo não oferecem garantia global entre termos. Ajustes entre respostas são distintos dos ajustes internos e não mudam as letras. A implementação não avalia FDR de contrastes entre respostas nem de múltiplos desdobramentos como família global. A validade dos testes marginais continua condicionada ao delineamento e ao motor.

Referências oficiais consultadas em 13/12/2026:
- R stats, p.adjust: https://stat.ethz.ch/R-manual/R-devel/library/stats/help/p.adjust.html
- R parallel, manual: https://cran.r-project.org/doc/manuals/r-release/packages/parallel/refman/parallel.html

## Auditoria estática

- 15/17 verificações aprovadas; as duas restantes são indisponibilidade do R e parse em R não realizado.
- 85 arquivos R inspecionados lexicalmente; nenhuma falha de delimitadores. Não constitui teste de sintaxe R.
- 77 exportações originais preservadas; 3 novas, total de 80. Registro histórico dos 70 blocos preservado.
- 7 novos blocos de teste preparados, não executados. Documentação Rd candidata preparada manualmente a partir do roxygen, regeneração necessária. Vinheta bilíngue v28 e exemplos incluídos.

## Pendências

09D: integração das saídas em lote, testes diferenciais por resposta, verificação de equivalência serial/PSOCK no validador local, inspeção visual e exportação, teste de controle FDR com respostas correlacionadas. Etapa 10: simulações SIM01-SIM28, gates, equivalência numérica, cobertura, documentação e release. Não há certificação de inferência para motores cujo delineamento não pode ser verificado (por exemplo, glmmTMB com agrupamentos exigidos não verificados e sommer). A versão não está aprovada para publicação.

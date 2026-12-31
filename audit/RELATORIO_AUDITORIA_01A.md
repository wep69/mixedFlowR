# Auditoria inicial do mixedFlowR

Data 13/12/2026. Baseline 0.1.0.9000, commit indicado no ZIP 1b53129794039916a9e46e9d39afe5f34f03a596. Candidato de desenvolvimento 0.1.0.9001.

## Evidência real

- R e Rscript ausentes no PATH; apt-cache sem candidato disponível. Tentativas de invocar validação, R CMD check, testthat e simulações registradas em runtime_attempts.json. Nenhuma execução R ocorreu.
- Auditoria Python: 15 verificações aprovadas de 15 executáveis; duas indisponíveis (parse R e presença de R). 77 exportações, 70 blocos, 21 vinhetas, 11 arquivos de teste após mudanças. Lexical balance não é parse.
- Manifesto original: 168 entradas, 138 correspondências, 30 hashes divergentes, nenhuma ausente. Comparação em baseline_manifest_comparison.csv. Divergência não demonstra alteração maliciosa. A árvore R atual está presente no ZIP.
- O relatório original cita outputs/ e logs/ não incluídos no ZIP. O build_state histórico diz pass com 0 erros, 0 avisos, 1 nota, 53,74% de cobertura e bateria 4x1000; STATIC_VALIDATION.md histórico diz PENDING. Nenhum dos resultados históricos foi reexecutado. O snapshot declara 21 Rmd; inventário histórico de 20 pertence a outro ciclo.
- A recuperação da conversa do SCIENTIFIC_PACKAGE_BUILDER foi parcial. Fluxo delineamento, modelo, diagnóstico, estimandos, contrastes, incerteza e comunicação. O skill integral e os skills científicos personalizados não constam do catálogo disponível; equivalentes manuais nesta auditoria, sem agentes independentes.

## Backlog original

| ID | Prioridade atual | Evidência e providência |
|---|---|---|
| R01 | Alta para release | CSV marca 12 defined_not_run; build_state histórico declara quatro executados. Runner implementa somente SIM02,04,08,12 e chamada final comentada. Novo inventário separa histórico de execução atual; falta reconstruir oito cenários. |
| R02 | Média documental | Relatório afirma render e QA com ressalva; logs primários não acompanham ZIP. Não é defeito confirmado; repetir e arquivar. |
| R03 | Média | R/ presente no ZIP; 30 divergências do manifesto; preservar histórico e regenerar manifesto atual. |
| R04 | Média | Cópia histórica com erro de parse não incluída. Delimitadores atuais aprovados; parse real pendente. |
| R05 | Média | 77/72/5/0 é alegação histórica, CSV citado ausente; inventário atual de 77 exportações não prova execução. |
| R06 | Alta ambiental | Relatório registra TMB 1.9.23 compilado vs 1.9.25 em execução; repetir em biblioteca isolada, reinstalar glmmTMB compatível com TMB e revalidar. Não ocultar aviso. |
| R07 | Baixa | Aviso S3 de clubSandwich relatado, não reproduzido. Testar ordens sandwich/clubSandwich em processos R novos e comparar CR2. |
| R08 | Alta inferencial | Avisos históricos de Hessiana, NaN e false convergence em espacial/Toeplitz; corrigido diagnóstico parcial, falta reproduzir e avaliar identificabilidade, escala e otimizador mantendo modelo. |
| R09 | Média ambiental | Cinco funções dependentes de Stan bloqueadas historicamente. Guardas de classe e erro Stan com contexto incluídos; toolchain não testado. |

## Outros achados

| ID | Prioridade | Achado | Estado |
|---|---|---|---|
| A01 | Alta | random/correlation/zi/disp ignoráveis com engine incompatível; weights ignorado no lme4/glmmTMB. | Corrigido no código, testar equivalência. |
| A02 | Alta | Gaussian não identidade podia cair em lmer; beta avalia RHS com barras aleatórias. | Correção candidata, validar domínio e link. |
| A03 | Alta | mixed_diagnose assume sucesso para engines sem avaliação; glmmTMB verifica só Hessiana. | Correção parcial, NA quando desconhecido e código de otimização. |
| A04 | Alta | bootstrap fixo descarta nomes; SD residual duplicado e nomes repetidos para inclinações. | Corrigido, rótulos mais específicos; mantém SD, não variância. |
| A05 | Alta | mixed_compare LRT não verifica sempre mesmas observações, aninhamento, mesmo motor e fronteira de variância; restrição REML incompleta para nlme/glmmTMB. | Pendente. |
| A06 | Alta | mixed_cld único alfabeto; não registra família e df por contraste; mixed_contrasts padrão Tukey não serve para contraste planejado. | Pendente. |
| A07 | Alta | mixed_boot confunde estimando SD com variance e rota confintROB não filtra estimando; cluster pode desalinhavar com NA; métricas de falhas ausentes. | Parcial, verificar API e amostras. |
| A08 | Alta | mixed_table anova chama anova nativo sem registrar método; tabela glmmTMB só cond; coeficiente transformado não é média. | Pendente. |
| A09 | Média | ICC, BLUP com incerteza, componentes de variância, lote, Word/Excel, vdiffr, bootstrap de letras ausentes ou parciais. | Pendente. |
| A10 | Alta | Bateria mede proporção de estimativas finitas como convergência; SIM08 mede beta e não phi; SIM02 não reporta variâncias; SIM04 contamina interceptos de grupos, não demonstra viés de inclinação; SIM12 não mede cobertura. | Pendente, resultados históricos não certificam alvos. |
| A11 | Média | static_audit.py sobrescrevia build_state e fixava versão literal; checava campo roxygen divergente. | Corrigido. |

## Decisões e limitações

Não atualizar motores automaticamente. Não remover termos de modelo, ajustar famílias ou reduzir estrutura para obter convergência. Correções são candidatas e ainda não passaram em R; mudanças intencionais em chaves bootstrap e mensagens devem ser verificadas por testes de regressão. Nenhuma publicação, alteração GitHub ou promoção 1.0.0 realizada.

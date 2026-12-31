# Relatório da subfase 01D

Versão candidata 0.1.0.9004. Base: ZIP 0.1.0.9003_01C. A etapa inicial de auditoria está encerrada como desenvolvimento estático, não como certificação de funcionamento.

## Alterações

- Proveniência em `audit$provenance`: versão R, plataforma, versões dos motores e dependências carregadas relevantes, chamada nativa quando disponível, classe, opções de contrastes e horário. Não equivale a lockfile nem identifica automaticamente o commit de um motor.
- Captura de avisos nas rotas centrais de estimação e em chamadas diretas a SpATS, sommer, GAMLSS e brms; preservação da mensagem original e ausência de ajuste alternativo. `warning_capture` distingue rotas instrumentadas de rotas sem evidência. Avisos de carregamento anteriores à estimação, mensagens S3 e alguns caminhos de atualização ainda não são capturados integralmente.
- Verificação oficial de compatibilidade binária glmmTMB/TMB antes de ajustes pela interface central. Divergência explicitamente confirmada bloqueia o ajuste; impossibilidade de verificação gera aviso. Não é uma prova da compatibilidade Matrix/TMB nem de toda a ABI.
- `mixed_diagnose()` usa resíduos de resposta e IDs da amostra; resultados indisponíveis retornam status e razão. Gráficos de resíduos não apresentam painel vazio como diagnóstico válido. Para lme4/glmmTMB/robustlmm, vetores sem nomes são aceitos apenas na ordem documentada/assumida do model frame verificado, com comprimento exato; confirmar essa hipótese em cada versão local. Para nlme, exige-se identificação nativa nas matrizes de resíduos e ajustados. Modelos sem adaptador verificado não recebem IDs artificiais.
- `mixed_robust_influence()`, `mixed_contamination()` e `mixed_robust_vcov()` usam IDs para associar clusters. A agregação de contaminação conta flags, não soma rótulos nem associa resíduos ordenados à ordem original. Escala residual nula gera erro explícito. A independência entre clusters continua sendo hipótese científica a declarar.
- `nlme`: seleção de linhas mediante IDs de grupos para evitar que `getData()` sob `na.exclude` inclua linhas omitidas. Se a identificação falhar, o pacote não presume alinhamento.
- Convergência desconhecida permanece NA. Singularidade de lmer é registrada separadamente da convergência; erros de extração de resíduos, variância e simulação são expostos separadamente. Não se certifica um ajuste pela ausência de mensagens.
- Correção da limpeza de anexos temporários da search path caso a preparação de outro pacote falhe; não resolve a sobrescrita histórica de método S3 por clubSandwich.

## Evidência executada

15 de 15 verificações estáticas disponíveis passaram (17 registradas, duas indisponíveis por ausência de R). Cinco blocos de testes novos, não executados. API de 77 exportações preservada. Não houve parse R, testes, ajuste numérico, simulação, R CMD check nem renderização. A documentação Rd afetada foi atualizada manualmente, sujeita à regeneração roxygen2 local. Nenhum release aprovado.

## Pendências e decisões

R06: conferir instalação consistente Matrix, TMB e glmmTMB em sessão limpa; rodar modelos de controle e registrar versões. R07: registrar mensagens de carregamento e origem dos métodos S3 antes/depois de clubSandwich, verificar equivalência numérica; não suprimir mensagens nem forçar registro. R08: convergência espacial e Toeplitz depende dos dados/modelos e de simulação. R09: validar as cinco funções bayesianas com backend Stan, C++17 e posterior real. Adaptadores nlme, robustlmm e glmmTMB exigem testes de ordenação, na.omit, na.exclude, subset e pesos; testar fallback de vetores sem nomes, e não liberar rotas que falhem. As novas proteções são conservadoras e podem impedir diagnósticos previamente exibidos sem identificação suficiente. Preservar API, testar efeitos sobre consumidores do formato antigo. O controle de pseudorrepetição permanece triagem estrutural, não certificação da covariância ajustada. SIM01 a SIM28 e 22 gates continuam planejados; apenas quatro cenários históricos parcialmente implementados. Sem validação R até a etapa final conforme instrução do autor.

## Documentação oficial consultada

- glmmTMB, checkDepPackageVersion: https://glmmtmb.github.io/glmmTMB/reference/checkDepPackageVersion.html
- glmmTMB, dependências binárias: https://glmmtmb.github.io/glmmTMB/reference/reinstalling.html
- nlme, getData: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/getData.lme.html
- nlme, resíduos: https://stat.ethz.ch/R-manual/R-devel/library/nlme/html/residuals.lme.html
- lme4, resíduos: https://lme4.github.io/lme4/reference/residuals.merMod.html

Próxima subfase 02A: consolidar matriz de capacidades e versões oficialmente documentadas, distinguir recursos comprovados na documentação de integração efetivamente testada, e detalhar compatibilidade para repetição temporal/espacial multidimensional.

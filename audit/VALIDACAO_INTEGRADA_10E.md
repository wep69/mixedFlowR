# Validação integrada no Windows 11

Versão candidata 0.1.0.9051. Este procedimento não publica nem promove a versão.

## Preparação

Use Python 3.10 ou superior, R e Rscript da mesma instalação de R, Rtools correspondente à versão do R, Pandoc, LaTeX para o manual e as dependências declaradas em DESCRIPTION. Instale e verifique as dependências manualmente antes da validação; o executor não instala nem atualiza pacotes. `Rscript tools/install_dependencies.R .` instala apenas o núcleo e lista os demais. Para a validação completa, todos os Imports e Suggests precisam estar disponíveis, inclusive os motores especializados. Configure também o backend Stan selecionado. Não confunda carregamento de namespace com compilação ou validade numérica. Use uma pasta curta, não sincronizada, e espaço suficiente para os resultados. A biblioteca isolada recebe apenas o pacote candidato; as dependências existentes continuam acessíveis e são registradas.

## Execução

Descompacte o ZIP em `C:\mixed\mixedFlowR`. No PowerShell, entre nessa pasta. Execute inicialmente o perfil piloto (20 réplicas externas por configuração e 40 internas):

```powershell
cd C:\mixed\mixedFlowR
py -3 tools/validate_release.py --out C:\mixed\evidencias-piloto --profile pilot
$LASTEXITCODE
```

Se R não estiver no PATH, acrescente `--r-bin "C:\Program Files\R\R-X.Y.Z\bin"` substituindo X.Y.Z pela versão instalada. Alternativamente, use `./tools/validate_windows.ps1 -Out C:\mixed\evidencias-piloto -Profile pilot` em uma sessão PowerShell que permita scripts. Não é necessário alterar globalmente a política de execução: a chamada Python direta é suficiente. Para CmdStanR, indique `--stan-backend cmdstanr` ou `-StanBackend cmdstanr`; configure o backend antes.

Após corrigir as falhas do piloto, gere um novo snapshot com manifesto consistente. Use uma pasta de resultados nova em cada tentativa. Não altere o manifesto para esconder diferenças nem reutilize logs antigos. A versão de origem permanece intacta, e a regeneração ocorre numa cópia de trabalho. As alterações e correções legítimas precisam de registro e um novo snapshot identificável.

```powershell
py -3 tools/validate_release.py --out C:\mixed\evidencias-confirmatorias --profile confirmatory
$LASTEXITCODE
```

Perfil confirmatório: pelo menos 5.000 réplicas externas por configuração e 999 internas nos cenários de bootstrap. Pode exigir recursos computacionais substanciais. O piloto nunca serve para aprovar os critérios Monte Carlo. Não reduza o número de réplicas confirmatórias nem altere tolerâncias para obter aprovação.

## Interpretação

- Código 1: falha, bloqueio ou execução incompleta. Corrija a causa e repita a validação em pasta nova.
- Código 2: etapas executadas, mas revisão obrigatória. Não é aprovação científica.
- O executor não emite código de aprovação 0. A execução dos comandos não equivale à aprovação de cada gate.
- `execution.json` registra versão, hash do manifesto, ID, datas, comandos e códigos de saída; `gates.csv` registra os 22 gates e os requisitos de revisão; `evidence_index.csv` contém os hashes dos artefatos e logs fora da biblioteca e da cópia de trabalho. A cópia de trabalho deve ser preservada, especialmente se houver erro. O hash do tarball construído é registrado separadamente; a regeneração de Rd/NAMESPACE pode alterar o conteúdo em relação ao manifesto original, que identifica apenas a entrada. A etapa 10F deverá consolidar o manifesto do candidato final.
- `test-results.csv` e `.rds` distinguem falhas, avisos e testes pulados. Não classifique skip como sucesso; revise os motivos, especialmente vdiffr, dependências e caminhos especializados. As referências visuais novas necessitam inspeção humana; não aceite automaticamente snapshots novos. `generated/` arquiva Rd, NAMESPACE e snapshots existentes/produzidos. `docs/` contém o site se a compilação for bem-sucedida.
- `mixedFlowR.Rcheck/00check.log`: exigir zero ERROR e WARNING. NOTES exigem revisão. O check usa `--as-cran` com manual e vinhetas, sem as opções de supressão anteriores. A mera saída zero não basta.
- `dependencies/`: revisar duas ordens de carga, mensagens ABI, símbolos não exportados e CR2. Se necessário, corrigir as instalações de TMB, Matrix, glmmTMB e reiniciar R. Não editar o registro S3 externo.
- `bayes-smoke.rds` e `bayes-ppc.pdf`: smoke test das cinco funções, quando disponível. Conferir divergências, Rhat, ESS, Pareto k, priors e qualidade preditiva. Não aceitar compilação isolada como validação Bayes.
- `simulations/` e `simulation_gate_triage.csv`: examinar todos os denominadores, falhas e metas. O escopo de SIM01-SIM28 é parcial conforme `simulation_scope_10A.csv`. Ausência de uma métrica necessária impede aprovação, mesmo sem linha marcada como fail. G12/G21/G22 exigem avaliação científica e ampliação de cenários quando aplicável.

## Tratamento de falhas

Preserve todos os resultados. Identifique o gate e o comando no log; faça a correção mínima documentada em uma cópia separada. Não remova estratos, covariâncias ou testes para fazer o pacote passar. Em casos de pseudorrepetição, confirme a unidade de randomização por fator, unidade observada efetiva, agrupamentos, pareamento e reamostragem. A correção deve preservar a pergunta científica. O executor não realiza autocorreção de código nem promoção de versão. A aprovação e a preparação da 1.0.0 são responsabilidades da etapa 10F e exigem confirmação de todas as metas e repetição do check para o artefato final.

## Fontes oficiais consultadas

- R Core Team. Writing R Extensions, seção 1.3. https://cran.r-project.org/doc/manuals/R-exts.html
- CRAN. Checklist for CRAN submissions. https://cran.r-project.org/web/packages/submission_checklist.html
- testthat. Skipping tests. https://testthat.r-lib.org/articles/skipping.html
- testthat. Changelog. https://testthat.r-lib.org/news/

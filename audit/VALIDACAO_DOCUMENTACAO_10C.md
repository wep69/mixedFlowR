# Validação local da documentação do mixedFlowR

Versão candidata 0.1.0.9049. Procedimento para Windows 11, somente após o encerramento da sequência de desenvolvimento. Não executar sobre a única cópia do pacote. Não publicar automaticamente.

1. Extraia o ZIP em uma pasta de trabalho descartável, verifique o manifesto SHA-256 e mantenha o arquivo original intacto. Abra PowerShell com R e Rscript no PATH.
2. Instale as dependências de documentação no R, incluindo `roxygen2` >= 8.1.0, `knitr`, `rmarkdown`, `pkgdown` e os motores exigidos pelas vinhetas. Confirme Pandoc (`rmarkdown::pandoc_available()`). Para o manual PDF de R, configure a distribuição TeX conforme o ambiente local.
3. Na raiz da cópia do pacote, execute os comandos a seguir. Use um diretório externo para logs; o tarball é criado na raiz da cópia de trabalho. O arquivo `tools/validate_documentation.R` regenera os Rd e NAMESPACE, testa o parse dos Rd e constrói o site sem publicar.

```powershell
New-Item -ItemType Directory -Force ..\mixedflow-doc-evidence | Out-Null
Rscript --vanilla tools/validate_documentation.R . 2>&1 | Tee-Object ..\mixedflow-doc-evidence\documentation.log
if ($LASTEXITCODE -ne 0) { throw "Falha na documentação; inspecione o log." }
R CMD build . 2>&1 | Tee-Object ..\mixedflow-doc-evidence\build-vignettes.log
if ($LASTEXITCODE -ne 0) { throw "Falha na compilação das vinhetas." }
R CMD check --as-cran mixedFlowR_0.1.0.9049.tar.gz 2>&1 | Tee-Object ..\mixedflow-doc-evidence\check.log
if ($LASTEXITCODE -ne 0) { throw "Falha no R CMD check." }
```

4. Compare os 80 exports originais da candidata com o NAMESPACE regenerado, revise diferenças nos Rd e preserve evidências da versão do roxygen2. Inspecione `docs/articles/`, o índice de referências e as 30 vinhetas compiladas. A configuração pkgdown não indica um site publicado.
5. Revise cada código, tabela, figura, equação, citação, legenda, título e texto bilíngue; especialmente estratos, pseudorrepetição, letras e escala dos IC. Não considere exemplos `eval=FALSE` ou `dontrun` como executados. Registre erros, warnings, notas, exemplos não avaliados, caminhos opcionais e vignettes sem resultados.
6. Antes da promoção, execute a validação científica e de equivalência conforme `audit/simulation_scope_10A.csv`, os demais gates e o validador local final. Um build bem-sucedido não certifica adequação do modelo nem inferência.

O arquivo `tools/regenerate_docs.R` retira apenas os três Rd marcados explicitamente como snapshots manuais após backup, para permitir a regeneração pelo roxygen2. Se houver falha, descarte a cópia de trabalho ou revise integralmente as alterações antes de repetir. O conteúdo anterior permanece no ZIP original. O manifesto de uma cópia regenerada naturalmente diverge do manifesto do candidato e deve ser emitido novamente somente depois da revisão.

Documentação consultada em 13/12/2026: [roxygenize](https://roxygen2.r-lib.org/reference/roxygenize.html), [build_articles](https://pkgdown.r-lib.org/reference/build_articles.html), [build_site](https://pkgdown.r-lib.org/reference/build_site.html).

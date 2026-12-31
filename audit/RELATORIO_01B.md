# Subfase 01B Segurança do delineamento e pseudorrepetição

Versão 0.1.0.9002. A validação executável em R foi adiada por decisão do usuário para a etapa final no PC local. Este registro descreve implementação candidata, não validação estatística.

## Achados e intervenções

- A auditoria anterior usava bloco × tratamento principal × subtratamento para contar unidades do tratamento principal. Agora a triagem padrão usa bloco × tratamento principal, supondo uma parcela principal por combinação. Essa suposição não substitui identificadores reais.
- A lista `randomization` permite declarar a unidade de aplicação de cada tratamento entre unidades, com IDs compostos. Contagens de unidades observadas são separadas das contagens de linhas. Respostas ausentes não contam como replicação observada. IDs faltantes são rejeitados.
- Uma unidade por nível de tratamento, tratamentos entre unidades com múltiplos níveis dentro da mesma unidade, ausência de declaração e duplicação de chaves de medição são sinalizados. Dois ou mais IDs por nível não garantem inferência válida.
- `repeat_axes` admite até três eixos. Eixos repetidos não podem ser utilizados para inflar unidades de randomização. Chaves duplicadas são verificadas para um ID de sujeito global declarado; crie um ID composto antes de chamar quando necessário.
- `mixed_fit(..., design=list(...), design_action="error")` oferece bloqueio optativo antes da estimação para riscos estruturais definidos. Sem `design`, a API mantém o comportamento anterior. O modo padrão com design declarado é aviso. Nenhum modelo é reescrito automaticamente.
- Avisos nativos de ajuste são preservados e capturados. Número de observações e nomes de linhas do model.frame, quando disponíveis, ficam registrados. Se o tamanho da amostra mudar, a auditoria de entrada não certifica a amostra final; modo error bloqueia esse caso. Não é verificação de identidade de linhas nem certificação de G/R/V.

## Exemplo de uso

```r
d <- expand.grid(block=1:4, A=c("a","b"), B=c("x","y"), time=1:3)
d$wp <- interaction(d$block,d$A)
d$sp <- interaction(d$wp,d$B)
set.seed(123)
d$y <- rnorm(nrow(d))
a <- mixed_design_audit(d, "y", block="block", whole="A", sub="B",
  subject="sp", time="time", randomization=list(A="wp", B="sp"))
a$replication_by_treatment$A$replication
a$replication_by_treatment$B$replication
```

Por construção do exemplo, são esperadas quatro parcelas principais por nível de A e oito subparcelas por nível de B. Não são resultados de execução em R. Unidades podem compartilhar blocos ou outras dependências.

## Pendências de alta prioridade

Verificar a correspondência entre unidade de randomização declarada e componentes do modelo (incluindo efeitos fixos de bloco, agrupamentos aninhados e cruzados, covariâncias residuais, componentes espaciais e dependência em GLMM). Auditar amostra efetivamente usada, estrutura cruzada, confundimento com local/ambiente, randomização conjunta de combinações fatoriais, tratamentos dentro de unidades (crossover), amostras destrutivas, interferência espacial e número de unidades independentes para inferência e bootstrap. A triagem não prova independência e não certifica ausência de pseudorrepetição. Não tratar repetições técnicas como replicações biológicas.

## Testes

Cinco blocos testthat adicionados, ainda não executados. R CMD check, parse em R, inferência, simulações e regeneração roxygen2 permanecem pendentes. Rd atualizado manualmente para refletir a assinatura candidata.

# Relatório da subfase 02A

Versão 0.1.0.9005. Base 0.1.0.9004_01D. Pesquisa documental e auditoria de rotas, sem modificação de código R. As 24 linhas da matriz distinguem a capacidade nativa da integração mixedFlowR. Os estados formula_nativa e parcial não são certificações de funcionamento; candidato exige adaptador; nao_confirmado não equivale a impossibilidade. A matriz é um contrato de planejamento, não um seletor automático de motor.

## Achados e prioridades

| Prioridade | Achado observado em 01D | Ação prevista |
|---|---|---|
| Alta | mixed_ar1 usa intercepto aleatório e R em nlme, mas termo estruturado em G nos outros motores; os modelos não são automaticamente equivalentes | 03H: especificar G, R, intercepto e nugget separadamente |
| Alta | mixed_ar1 com nlme aceita argumento family sem utilizá-lo nesse ramo | 03H: rejeitar família incompatível explicitamente |
| Alta | mixed_toeplitz não torna explícita a escolha de dispersão residual | 03H: testar identificação de G e R; não impor dispformula silenciosamente |
| Alta | mixed_spatiotemporal recebe tempo e grupo, mas nenhuma coordenada espacial | 03J/03K: manter compatibilidade com aviso e interface verdadeiramente espaço-temporal |
| Alta | mixed_spatial_covariance cria um único grupo espacial constante | 03J: exigir identificação de campo independente e validar coordenadas |
| Alta | Não existe contrato nativo de produto de Kronecker para dois ou três eixos na interface central | 03K/03L: adaptador candidato sommer mmes/vsm, validar dimensão, ordem e escala |
| Alta | Declaração da unidade de randomização não prova que o modelo contém o estrato correspondente | 03G/03M: auditoria cruzada da estrutura ajustada, com bloqueio de inferência quando não verificável |
| Média | lme4 e robustlmm recentes oferecem G estruturada | 03H: validar versões, fórmulas, extração e inferência |
| Média | mmrm 0.3.19 é candidato marginal para repetições gaussianas, sem efeitos aleatórios explícitos | 03H: avaliar opcionalmente, não adicionar dependência antes do teste |

## Contrato científico de repetição e pseudorrepetição

Para cada fator de tratamento, declarar o nível de aplicação e randomização, ID globalmente único (ou chave composta), relação com bloco/campo, subunidades, eixos de medida e clusters independentes. Contar unidades de randomização por tratamento e combinação estimável, antes e depois da omissão. A independência é hipótese de delineamento, não consequência de uma chave única. Amostragem destrutiva não é repetição longitudinal do indivíduo; pode continuar correlacionada no nível da parcela. Réplicas técnicas não aumentam o número de unidades randomizadas. Blocos em campos diferentes não são necessariamente independentes se houver dependência residual entre campos.

Em parcelas subdivididas, exigir a representação da parcela principal e da subparcela conforme aplicação de A e B. Em subsubdivididas, adicionar o estrato de C. Em faixas, preservar os dois estratos de faixa e a interseção. A existência de uma AR1 não substitui nenhum desses estratos. A matriz G representa covariância de efeitos aleatórios; R é residual; V é marginal. Para GLMM registrar escala latente/condicional/marginal e distribuição, não interpretar automaticamente a dispersão como R gaussiana. CR2 não recupera replicação que não existe. Para um único campo, evitar inferir generalização entre campos a partir de muitas coordenadas.

Para produtos separáveis, definir ordem dos eixos, coordenadas e unidade de cada dimensão, permitir células faltantes apenas com submatriz coerente, verificar matriz positiva definida no interior e parâmetros no limite, e usar escala global identificável. Nunca tratar a soma de estruturas como produto. Estrutura UN com m ocasiões exige m(m+1)/2 parâmetros antes de componentes adicionais; m=12 implica 78 parâmetros e m=60 implica 1830. São contagens teóricas, não limiares de aprovação. Comparar complexidade, número de unidades independentes, cobertura e convergência. A separabilidade é hipótese a avaliar em SIM23.

## Critérios locais a incorporar

- SIM13/14: tempo regular e irregular, lacunas, ordem embaralhada, equivalência de V quando declarada.
- SIM15/16: heterogeneidade e identificação de dispersão, Toeplitz/UN, poucos blocos.
- SIM17/18/22: campos independentes, coordenadas e unidades, anisotropia, família GLMM.
- SIM19/20/23: produto duplo/triplo, permutação de eixos, células ausentes, estrutura não separável.
- SIM25/26/27/28: inflação artificial de n por subamostras, estratos omitidos, perdas de unidades, amostragem destrutiva, confundimento espacial; testar erro tipo I com IC de Monte Carlo.

Nenhum dos cenários foi executado. Os casos e critérios são requisitos para implementação, não novos testes R. Nenhum motor foi instalado ou atualizado. Os documentos oficiais consultados e o CSV de capacidades acompanham o pacote. Próxima subfase 02B: revisão bibliográfica focada em inferência com poucos blocos, testes de variância, bootstrap, BLUP e pseudorrepetição. 02C: protocolo de equivalência e contratos executáveis de capacidades.

# Redes: reintroduzidas, dependentes de floresta e candidatas (scripts 06–08)

Substituem os antigos 06–11 (`06_listas-especies.R` … `11_potencial-efeito-landim.R`,
`R/funcoes_meridian.R`), removidos em 12/11/2026. Eles continuam no histórico do git
(commit `d3e160a`) se precisar recuperar algo.

Scripts novos, independentes do `04_networks.R` (nenhum script da Luísa foi alterado).
Rodar a partir da raiz do projeto. Tabelas saem em `outputs/`, figuras em `figures/`.

| Script | O que faz | Precisa de |
|---|---|---|
| `R/funcoes_redes.R` | leitura e padronização (com cache), redes por site, métricas, comparação com/sem + nulo, figura com/sem | — |
| `06_redes-reintroduzidas.R` | rede do PNT **com** (reintroduzidas destacadas) e **sem** as 3 reintroduzidas (tucano, cutia, bugio), **nas duas versões de rede** | `data/`, `data/NeoFrugivory/`, `data/datasets.for.gbm.RData` |
| `07_redes-dependentes-floresta.R` | redes com e sem os frugívoros dependentes de floresta, por site e Rio inteiro, **nas duas versões de rede** | listas IUCN (`data/especies_exclusivas_floresta.csv`, `data/especies_floresta_maior_importancia.csv`) + as do 06 |
| `08_candidatas-reintroducao.R` | para cada candidata: (a) crédito de interações ecológicas (Genes et al. 2017: nº de plantas do PNT que a candidata consome nas fontes), (b) interações únicas, (c) contribuição funcional (Landim et al. 2024), **nas duas versões de rede** (na versão espécie, a comunidade de consumidores do artigo é refeita com as dietas no nível de espécie; a validação contra o artigo é só na versão gênero) | `data/candidatas_reintroducao_workshop.csv`, `data/landim2024/` |
| `09_rede-especie-especie-pnt.R` | descreve a versão espécie x espécie do PNT: o que cada fonte acrescenta, cobertura e métricas; figura com frugívoros coloridos pela dependência de floresta (IUCN) | como no 06 + listas IUCN |

Pacotes: dplyr, tidyr, purrr, stringr, readr, tibble, ggplot2, igraph, bipartite, ks, rgbif, flora
(readxl se a planilha do 07 for .xlsx; ggrepel opcional, melhora os rótulos das figuras).

## Definições
- **Duas versões de rede** (decisão de 24–25/11/2026; 06, 07 e 08 rodam as duas, coluna `versao` nas saídas):
  - `especie_genero`: frugívoro **espécie** x planta **gênero**, interações **só do ATLANTIC-frugivory**.
  - `especie_especie`: frugívoro **espécie** x planta **espécie**, interação se registrada em **qualquer** uma de três
    fontes: ATLANTIC-frugivory, NeoFrugivory, Fricke et al. 2022 (meta-rede de Fricke & Svenning 2020, em
    `data/datasets.for.gbm.RData`, objeto `int.set`, só `outcome == 1`). Plantas sem epíteto ficam de fora.
  - Nas duas: binária, e o par só entra se frugívoro e planta foram registrados no site (`comunidades`).
- Padronização: GBIF backbone (animais) e Flora do Brasil (plantas), por nome. A primeira rodada consulta as APIs
  e salva `outputs/cache_tax_animais.rds` e `outputs/cache_tax_plantas.rds`; as seguintes usam o cache.
  **Sem internet, os nomes ficam sem padronizar (com aviso) — não interpretar resultados assim.**
- **Sem exceções** (24/11/2026): só entram espécies registradas no site em `comunidades`; ninguém é forçado como presente.
- Nulo (06 e 07): remover k frugívoros sorteados entre os "outros" (não reintroduzidos / não dependentes),
  k = nº de espécies removidas. `z > 0` = o grupo removido muda a rede mais que k espécies quaisquer.
- (b) no 08: gêneros do PNT na dieta da candidata que não têm **nenhum** dispersor na rede atual do PNT
  (com as reintroduzidas, sem a própria candidata).

## Avisos
- **Jabuti**: fora de todas as redes (sem registro no ATLANTIC-frugivory e sem répteis em `comunidades`). As reintroduzidas
  analisadas são tucano, cutia e bugio.
- **(a) e esforço amostral**: espécies muito estudadas (muriqui, 167 estudos) acumulam mais interações só por isso.
  Ver a coluna `n_estudos`.
- **(c) Landim et al. 2024**: a validação reproduz o caso de estudo (cutia > bugio em todo θ; A_bugio = 0.43 vs
  0.44 no artigo; A_cutia = 0.94 vs 0.99). A Eq. 6 usa S∩R no numerador, senão passa de 1. Candidatas com
  < 10 plantas do PNT com atributos ficam sem (c). Para espécies dentro de um grupo agregado do
  `ConsumersPNT` (ex.: macaco-prego em "Primates") não dá pra tirá-las de C, e o (c) subestima a contribuição.
- **Robustez**: calculada sobre as plantas que estão na rede; perder a única dispersora de uma planta tira a planta
  da rede. Ler junto com `plantas_com_dispersor` e `plantas_orfas`.
- **07**: dois critérios. `estrito` = só habitats florestais na IUCN; `amplo` = estrito + floresta de "maior importância"
  (união, porque as listas não são aninhadas). No amplo ~60% dos frugívoros viram "dependentes" e não sobram
  não-dependentes suficientes para o nulo — tratar o amplo como limite superior, não como resultado principal.
  Quem não está nas listas conta como não dependente, inclusive espécies sem avaliação da IUCN.

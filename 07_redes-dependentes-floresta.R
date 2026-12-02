#################################################################
######## 07 — Redes com e sem as espécies dependentes de floresta
#################################################################
# Pergunta: o que a rede de frugivoria de cada área (e do Rio inteiro)
# perde sem os frugívoros que dependem de floresta — i.e., as espécies
# que, plausivelmente, só persistem por causa das UCs?
#
# Tudo roda nas DUAS versões de rede (ver VERSOES em R/funcoes_redes.R):
#   especie_genero  = frugívoro espécie x planta gênero,
#                     interações só do ATLANTIC-frugivory
#   especie_especie = frugívoro espécie x planta espécie, interações do
#                     ATLANTIC-frugivory + NeoFrugivory + Fricke et al. 2022
# Nas duas, só entram espécies registradas no site (comunidades).
#
# Dados de dependência (IUCN, compilados pela aluna), duas listas:
#   data/especies_exclusivas_floresta.csv      — TODOS os habitats da
#       espécie na IUCN são florestais (tem_outro_habitat = FALSE)
#   data/especies_floresta_maior_importancia.csv — floresta marcada como
#       habitat de "maior importância" na IUCN
# As listas não são aninhadas: 14 espécies só-floresta (ex.: paca,
# veado-mateiro, Sturnira lilium) não aparecem na lista de "maior
# importância". Por isso:
#   estrito = só-floresta
#   amplo   = só-floresta  OU  floresta de maior importância (união)
# As listas só trazem as espécies dependentes. Quem não está na lista
# conta como NÃO dependente — inclusive espécies sem avaliação da IUCN.
#
# Nulo: remover o mesmo nº de frugívoros NÃO dependentes, sorteados ao
# acaso. z < 0 em plantas_com_dispersor / NODF / robustez = perder as
# dependentes de floresta desestrutura a rede mais do que perder
# espécies quaisquer. Como no script 06
#
# Saídas (coluna `versao` nas tabelas):
#   outputs/07_cobertura_dependencia.csv
#   outputs/07_metricas_com_sem_dependentes.csv
#   figures/07_rede_<versao>_<site>_<criterio>.png / .pdf

source("R/funcoes_redes.R")
set.seed(42)
N_NULOS <- 100

# ============================================================
# CONFIGURAÇÃO
# ============================================================
SITES_ANALISE <- c("rio_total", "outside_ucs", "inside_ucs",
                   "inside_pnt", "inside_pedrabranca", "inside_mendanha")
SITES_FIGURA  <- c("rio_total", "inside_ucs", "outside_ucs")

# ============================================================
# 1. Listas de dependentes
# ============================================================
# Listas IUCN (data/especies_exclusivas_floresta.csv e
# data/especies_floresta_maior_importancia.csv), lidas e padronizadas por
# ler_dependencia_floresta() em R/funcoes_redes.R (a mesma usada no 09).
#   estrito = só as exclusivas de floresta
#   amplo   = exclusivas + floresta de maior importância (união das listas)
dep <- ler_dependencia_floresta()
criterios <- list(
  estrito = dep$nome[dep$dependencia == "só floresta"],
  amplo   = dep$nome
)
cat("Espécies dependentes de floresta — estrito:", length(criterios$estrito),
    "| amplo:", length(criterios$amplo), "\n")

com <- ler_comunidades()
ints <- ler_interacoes_versoes()   # list(especie_genero, especie_especie)

# ============================================================
# 2. Quantas dependentes estão de fato nas redes?
# ============================================================
# Muitas espécies das listas não são frugívoras (não têm interação em
# nenhuma das fontes da versão) e por isso nunca entram na rede.
# redes[[versao]][[site]]
redes <- imap(ints, function(int, v)
  map(set_names(SITES_ANALISE), ~ rede_site_versao(int, v, com, sites[[.x]])))
cobertura <- imap_dfr(redes, function(rv, v) imap_dfr(rv, function(el, s) {
  f <- unique(el$frug)
  imap_dfr(criterios, ~ tibble(
    versao = v, site = s, criterio = .y, n_frugivoros_rede = length(f),
    n_dependentes_na_rede = sum(f %in% .x),
    dependentes_na_rede = paste(sort(intersect(f, .x)), collapse = "; ")))
}))
print(cobertura %>% select(-dependentes_na_rede))
write_csv(cobertura, "outputs/07_cobertura_dependencia.csv")

# ============================================================
# 3. Com vs sem dependentes de floresta, por versão, site e critério
# ============================================================
metricas <- imap_dfr(redes, function(rv, v) imap_dfr(criterios, function(dep, crit) {
  imap_dfr(rv, function(el, s) {
    B <- para_matriz(el)
    comparar_remocao(B, remover = dep, pool = setdiff(rownames(B), dep),
                     n_nulos = N_NULOS, rotulo = s) %>%
      mutate(versao = v, criterio = crit, .before = 1)
  }, .progress = paste(v, "- critério", crit))
})) %>%
  rename(site = cenario)
print(metricas %>% select(versao, criterio, site, metrica, com, sem, delta, z, p_nulo_maior_igual),
      n = Inf, width = Inf)
write_csv(metricas, "outputs/07_metricas_com_sem_dependentes.csv")

# ============================================================
# 4. Figuras
# ============================================================
for (v in names(redes)) for (crit in names(criterios)) for (s in SITES_FIGURA) {
  el  <- redes[[v]][[s]]
  dep <- criterios[[crit]]
  if (!any(el$frug %in% dep)) next
  p <- plot_com_sem(el, destaque = dep,
                    titulo = paste0("Rede de frugivoria - ", s, " (critério ", crit, ")\n", VERSOES[[v]]),
                    rotulo_planta = ROTULO_PLANTA[[v]],
                    rotulo_com = "Com as dependentes de floresta",
                    rotulo_sem = "Sem as dependentes de floresta",
                    rotulo_destaque = "dependente de floresta",
                    cor_destaque = "#d95f02",
                    rotular = sum(unique(el$frug) %in% dep) <= 25)
  arq <- paste0("figures/07_rede_", v, "_", s, "_", crit)
  ggsave(paste0(arq, ".png"), p, width = 14, height = 7.5, dpi = 300, bg = "white")
  ggsave(paste0(arq, ".pdf"), p, width = 14, height = 7.5)
}

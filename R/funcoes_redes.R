#################################################################
######## Funções compartilhadas — scripts 06, 07 e 08 ###########
#################################################################
# Carregado via source("R/funcoes_redes.R"), a partir da raiz do projeto.
# Não altera nenhum script da Luísa; só lê os arquivos em data/.
#
# Convenções (as mesmas do 04_networks.R):
#  - rede "mista": frugívoro ESPÉCIE x planta GÊNERO, binária;
#  - interação = co-ocorrência estrita: o par existe no ATLANTIC-frugivory
#    E os dois táxons foram registrados no site (comunidades);
#  - nomes padronizados por NOME (join, nunca por posição): GBIF backbone
#    pra animais (rgbif) e Flora do Brasil pra plantas (flora).
#
# A padronização do ATLANTIC-frugivory é lenta (API do GBIF), então o
# resultado fica em cache em outputs/cache_tax_*.rds. Apague esses
# arquivos pra refazer do zero.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(readr)
  library(tibble)
  library(ggplot2)
  library(igraph)
  library(ks)
})

dir.create("outputs", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

binomio <- function(x) word(str_squish(x), 1, 2)   # tira autor (flora::get.taxa devolve com autor)
genero  <- function(x) word(str_squish(x), 1)

# ------------------------------------------------------------
# Sites (mesma definição do 04_networks.R) + Rio inteiro
# ------------------------------------------------------------
sites <- list(
  rio_total          = "todos",   # todos os registros, qualquer location_status
  outside_ucs        = "outside_ucs",
  inside_ucs         = c("PARQUE NATURAL MUNICIPAL DA SERRA DO MENDANHA",
                         "PARQUE ESTADUAL DA PEDRA BRANCA",
                         "PARQUE NACIONAL DA TIJUCA"),
  inside_mendanha    = "PARQUE NATURAL MUNICIPAL DA SERRA DO MENDANHA",
  inside_pedrabranca = "PARQUE ESTADUAL DA PEDRA BRANCA",
  inside_pnt         = "PARQUE NACIONAL DA TIJUCA"
)
# Obs.: "outside_ucs" é só o location_status "outside_ucs" (como no 04);
# APAs e parques municipais entram em rio_total, mas não em outside_ucs.

# ------------------------------------------------------------
# Padronização taxonômica com cache
# ------------------------------------------------------------
# Sinônimos aplicados ANTES de consultar o GBIF (casos conhecidos em
# que a grafia da base de interações não casa com a das comunidades).
SINONIMOS_ANIMAIS <- c(
  "Alouatta clamitans"      = "Alouatta guariba",
  "Cebus nigritus"          = "Sapajus nigritus"
)

ler_cache <- function(cache) {
  if (file.exists(cache)) readRDS(cache) else tibble(original = character(), padronizado = character())
}

# Devolve o nome padronizado de cada elemento de x (mesmo comprimento de x).
padronizar_animais <- function(x, cache = "outputs/cache_tax_animais.rds") {
  x0 <- str_squish(x)
  x1 <- coalesce(unname(SINONIMOS_ANIMAIS[x0]), x0)
  tab <- ler_cache(cache)
  faltam <- setdiff(unique(na.omit(x1)), tab$original)
  if (length(faltam)) {
    message("GBIF backbone: consultando ", length(faltam), " nomes de animais (salvo em ", cache, ")")
    novo <- tryCatch({
      bb <- rgbif::name_backbone_checklist(faltam, bucket_size = 50, sleep = 3)
      if (!"species" %in% names(bb)) bb$species <- NA_character_
      tibble(original = bb$verbatim_name, padronizado = bb$species) %>% distinct(original, .keep_all = TRUE)
    }, error = function(e) NULL)
    if (is.null(novo)) {
      warning("Sem acesso ao GBIF: ", length(faltam), " nomes de animais ficam SEM padronizar ",
              "(não vão pro cache). Rode de novo com internet.", call. = FALSE)
      tab <- bind_rows(tab, tibble(original = faltam, padronizado = faltam))
    } else {
      tab <- bind_rows(tab, novo); saveRDS(tab, cache)
    }
  }
  tab$padronizado[match(x1, tab$original)]
}

padronizar_plantas <- function(x, cache = "outputs/cache_tax_plantas.rds") {
  x0 <- str_squish(x)
  tab <- ler_cache(cache)
  faltam <- setdiff(unique(na.omit(x0)), tab$original)
  if (length(faltam)) {
    message("Flora do Brasil: consultando ", length(faltam), " nomes de plantas (salvo em ", cache, ")")
    novo <- tryCatch({
      fl <- flora::get.taxa(faltam, domain = TRUE)
      tibble(original = fl$original.search, padronizado = binomio(fl$scientific.name)) %>%
        distinct(original, .keep_all = TRUE)
    }, error = function(e) NULL)
    if (is.null(novo)) {
      warning("Pacote flora indisponível: ", length(faltam), " nomes de plantas ficam SEM padronizar ",
              "(não vão pro cache).", call. = FALSE)
      tab <- bind_rows(tab, tibble(original = faltam, padronizado = faltam))
    } else {
      tab <- bind_rows(tab, novo); saveRDS(tab, cache)
    }
  }
  tab$padronizado[match(x0, tab$original)]
}

# ------------------------------------------------------------
# Leitura dos dados
# ------------------------------------------------------------

ler_comunidades <- function(arq = "data/comunidades_clean.csv") {
  read_csv(arq, show_col_types = FALSE,
           col_select = c(group, order, family, species, location_status,
                          species_padronizado, genero_padronizado)) %>%
    filter(group %in% c("birds", "mammals", "plants"), !is.na(species_padronizado),
           # mesmos filtros de táxons marinhos do 04_networks.R
           !order %in% c("Cetacea", "Sphenisciformes", "Procellariiformes"),
           !family %in% c("Otariidae", "Phocidae", "Delphinidae", "Fregatidae",
                          "Sulidae", "Laridae", "Stercorariidae"),
           !species %in% c("Fregata magnificens", "Larus dominicanus")) %>%
    mutate(nome   = binomio(species_padronizado),
           genero = coalesce(genero_padronizado, genero(nome)))
}

# ATLANTIC-frugivory -> pares (frugívoro espécie, planta gênero) padronizados
ler_atfrug <- function(arq = "data/ATLANTIC_frugivory.csv") {
  af <- read_delim(arq, delim = ";", locale = locale(encoding = "latin1"),
                   col_types = cols(.default = "c"), show_col_types = FALSE) %>%
    mutate(across(c(Frugivore_Species, Plant_Species), str_squish)) %>%
    filter(!is.na(Frugivore_Species), !is.na(Plant_Species),
           Frugivore_Species != "", Plant_Species != "",
           !Frugivore_Species %in% c("Animal-oriented", "Plant-oriented", "Network study"))
  af %>%
    mutate(frug = padronizar_animais(Frugivore_Species),
           planta_genero = genero(padronizar_plantas(Plant_Species))) %>%
    filter(!is.na(frug), !is.na(planta_genero)) %>%
    group_by(frug) %>% mutate(n_estudos_frug = n_distinct(`Study reference`)) %>%
    group_by(frug, planta_genero) %>%
    summarise(n_registros = n(), n_estudos = n_distinct(`Study reference`),
              n_estudos_frug = first(n_estudos_frug), .groups = "drop") %>%
    mutate(fonte = "ATLANTIC-frugivory")
}

# Rede por gênero de planta: SÓ ATLANTIC-frugivory, sem exceções
# (decisão de 24/11/2026). Espécies sem registro no ATLANTIC-frugivory
# ficam fora dessas redes.
ler_interacoes <- function() ler_atfrug()

# ------------------------------------------------------------
# Presença por site e redes
# ------------------------------------------------------------
filtrar_site <- function(com, locs) {
  if (identical(locs, "todos")) com else filter(com, location_status %in% locs)
}
frugivoros_site <- function(com, locs) {
  filtrar_site(com, locs) %>% filter(group %in% c("birds", "mammals")) %>% pull(nome) %>% unique()
}
plantas_site <- function(com, locs) {
  filtrar_site(com, locs) %>% filter(group == "plants") %>% pull(genero) %>% unique()
}

rede_site <- function(int, com, locs) {
  int %>%
    filter(frug %in% frugivoros_site(com, locs),
           planta_genero %in% plantas_site(com, locs)) %>%
    distinct(frug, planta_genero)
}

para_matriz <- function(el, col_planta = NULL) {
  if (is.null(col_planta)) col_planta <- if ("planta" %in% names(el)) "planta" else "planta_genero"
  el <- distinct(el, frug, .data[[col_planta]])
  m <- unclass(table(factor(el$frug), factor(el[[col_planta]])))
  m[m > 0] <- 1
  storage.mode(m) <- "numeric"
  m
}

# ------------------------------------------------------------
# Rede ESPÉCIE x ESPÉCIE (frugívoro espécie x planta espécie)
# ------------------------------------------------------------
# Nesta resolução, um par interage se os
# dois co-ocorrem no site E a interação foi registrada em QUALQUER uma de
# três fontes — ATLANTIC-frugivory, NeoFrugivory (Fuzessy & Pizo 2025) ou
# Fricke et al. 2022 (meta-rede global de Fricke & Svenning 2020; ver
# ler_fricke_especie()). As redes por GÊNERO de planta
# (acima, scripts 04, 06–08) continuam só com o ATLANTIC-frugivory.
#
# Todos os nomes passam pela mesma padronização (GBIF / Flora do Brasil)
# usada nas comunidades, então o cruzamento é por nome padronizado.
# Plantas sem epíteto (ex.: "Miconia sp.") ficam de fora nesta resolução.

eh_binomio <- function(x) !is.na(x) & str_detect(x, "^[A-Z][a-z]+ [a-z-]+$") &
  !str_detect(x, " (sp|spp|cf|aff|indet)$")

resumir_pares <- function(df, fonte) {
  df %>%
    filter(eh_binomio(frug), eh_binomio(planta)) %>%
    group_by(frug, planta) %>%
    summarise(n_registros = n(), .groups = "drop") %>%
    mutate(fonte = fonte)
}

ler_atfrug_especie <- function(arq = "data/ATLANTIC_frugivory.csv") {
  read_delim(arq, delim = ";", locale = locale(encoding = "latin1"),
             col_types = cols(.default = "c"), show_col_types = FALSE) %>%
    mutate(across(c(Frugivore_Species, Plant_Species), str_squish)) %>%
    filter(!is.na(Frugivore_Species), !is.na(Plant_Species),
           Frugivore_Species != "", Plant_Species != "",
           !Frugivore_Species %in% c("Animal-oriented", "Plant-oriented", "Network study")) %>%
    mutate(frug   = padronizar_animais(Frugivore_Species),
           planta = binomio(padronizar_plantas(Plant_Species))) %>%
    resumir_pares("ATLANTIC-frugivory")
}

# NeoFrugivory: usa os nomes "current" do próprio banco (Plant_sp_current,
# vertebrate_sp_current) e depois a mesma padronização das comunidades.
# Plant_sp_current == "sp" = registro só no nível de gênero (descartado).
ler_neofrugivory_especie <- function(dir = "data/NeoFrugivory") {
  ler <- function(f) read_tsv(file.path(dir, f), col_types = cols(.default = "c"), show_col_types = FALSE)
  vert <- ler("Vertebrates.txt") %>% distinct(vertebrate_sp_paper, .keep_all = TRUE)
  pl   <- ler("Plants.txt") %>% distinct(Plant_sp_paper, .keep_all = TRUE)
  ler("Interactions.txt") %>%
    left_join(vert %>% select(Animal_sp_paper = vertebrate_sp_paper, sp = vertebrate_sp_current),
              by = "Animal_sp_paper") %>%
    left_join(pl %>% select(Plant_sp_paper, pl_sp = Plant_sp_current), by = "Plant_sp_paper") %>%
    mutate(pl_sp = if_else(is.na(pl_sp) | pl_sp %in% c("sp", "NA"), Plant_sp_paper, pl_sp),
           frug   = padronizar_animais(str_replace_all(coalesce(sp, Animal_sp_paper), "_", " ")),
           planta = binomio(padronizar_plantas(str_replace_all(pl_sp, "_", " ")))) %>%
    resumir_pares("NeoFrugivory")
}

# Fricke et al. 2022 (Science, "The effects of defaunation on plants'
# capacity to track climate change"; repositório global-dispersal-change):
# `datasets.for.gbm.RData`, objeto `int.set` — a meta-rede global de
# Fricke & Svenning 2020. Uma linha por par animal x planta por rede
# local. Só entram pares com interação observada: outcome == 1, que no
# arquivo é idêntico a value > 0 (23.896 linhas; conferido em 24/11/2026).
FRICKE_ARQ        <- "data/datasets.for.gbm.RData"
FRICKE_OBJ        <- "int.set"
FRICKE_COL_ANIMAL <- "animal.phylo.id"
FRICKE_COL_PLANTA <- "plant.phylo.id"

ler_fricke_especie <- function(arq = FRICKE_ARQ, obj = FRICKE_OBJ,
                               col_animal = FRICKE_COL_ANIMAL, col_planta = FRICKE_COL_PLANTA) {
  if (!file.exists(arq))
    stop("Não achei o arquivo do Fricke em '", arq, "'. Copie datasets.for.gbm.RData para data/ ",
         "ou rode com FONTES sem \"fricke\".", call. = FALSE)
  e <- new.env()
  load(arq, envir = e)
  if (!exists(obj, envir = e, inherits = FALSE))
    stop("O arquivo não tem o objeto '", obj, "'. Objetos: ", paste(ls(e), collapse = ", "), call. = FALSE)
  d <- as_tibble(get(obj, envir = e))
  faltam <- setdiff(c(col_animal, col_planta), names(d))
  if (length(faltam)) stop("Colunas não encontradas: ", paste(faltam, collapse = ", "),
                           ". Colunas: ", paste(names(d), collapse = ", "), call. = FALSE)
  if ("outcome" %in% names(d)) {
    message("Fricke: usando só outcome == 1"); d <- filter(d, as.character(outcome) == "1")   # outcome é fator: as.numeric() daria o código do nível
  } else if ("value" %in% names(d)) {
    message("Fricke: usando só value > 0"); d <- filter(d, as.numeric(as.character(value)) > 0)
  } else warning("Fricke: sem coluna outcome/value — usando todas as linhas como interação.", call. = FALSE)
  d %>%
    transmute(frug   = padronizar_animais(str_replace_all(.data[[col_animal]], "_", " ")),
              planta = binomio(padronizar_plantas(str_replace_all(.data[[col_planta]], "_", " ")))) %>%
    resumir_pares("Fricke et al. 2022")
}

# União das fontes: uma linha por par, com uma coluna lógica por fonte.
# `fontes` permite rodar sem alguma (ex.: enquanto o Fricke não está em data/).
ler_interacoes_especie <- function(fontes = c("atfrug", "neo", "fricke")) {
  leitores <- list(atfrug = ler_atfrug_especie, neo = ler_neofrugivory_especie,
                   fricke = ler_fricke_especie)
  bind_rows(map(leitores[fontes], ~ .x())) %>%
    group_by(frug, planta) %>%
    summarise(em_atfrug = any(fonte == "ATLANTIC-frugivory"),
              em_neo    = any(fonte == "NeoFrugivory"),
              em_fricke = any(fonte == "Fricke et al. 2022"),
              fontes    = paste(sort(unique(fonte)), collapse = " + "),
              .groups = "drop")
}

# Dependência de floresta (IUCN, listas da aluna) — mesma leitura do 07.
# Devolve uma classe por espécie padronizada:
#   "só floresta"                   = todos os habitats IUCN são florestais (critério estrito)
#   "floresta de maior importância" = não é só-floresta, mas floresta é habitat de maior importância
# Quem não está em nenhuma lista fica fora da tabela (= não dependente ou sem avaliação).
ler_dependencia_floresta <- function(arq_exclusivas = "data/especies_exclusivas_floresta.csv",
                                     arq_maior_imp  = "data/especies_floresta_maior_importancia.csv") {
  # Os dois arquivos têm a coluna `species` (nome da espécie); só ela é usada.
  ler_lista <- function(arq) {
    x <- str_squish(read_csv(arq, show_col_types = FALSE)$species)
    unique(x[!is.na(x) & x != ""])
  }
  excl <- unique(na.omit(padronizar_animais(binomio(ler_lista(arq_exclusivas)))))
  maior <- unique(na.omit(padronizar_animais(binomio(ler_lista(arq_maior_imp)))))
  bind_rows(tibble(nome = excl, dependencia = "só floresta"),
            tibble(nome = setdiff(maior, excl), dependencia = "floresta de maior importância"))
}

plantas_especie_site <- function(com, locs) {
  filtrar_site(com, locs) %>% filter(group == "plants", eh_binomio(nome)) %>% pull(nome) %>% unique()
}

rede_site_especie <- function(int_sp, com, locs) {
  int_sp %>%
    filter(frug %in% frugivoros_site(com, locs),
           planta %in% plantas_especie_site(com, locs))
}

# ------------------------------------------------------------
# AS DUAS VERSÕES DE REDE (decisão do grupo, 24–25/11/2026)
# ------------------------------------------------------------
# Toda análise de rede (06, 07) roda nas duas versões:
#   especie_genero  = frugívoro espécie x planta GÊNERO, interações só do
#                     ATLANTIC-frugivory
#   especie_especie = frugívoro espécie x planta ESPÉCIE, interações do
#                     ATLANTIC-frugivory + NeoFrugivory + Fricke et al. 2022
# Nas duas, o par só entra se frugívoro e planta foram registrados no site
# (comunidades). Sem exceções e sem espécies forçadas.
# As duas listas de interação usam a mesma coluna `planta`, então o resto
# do código (matriz, métricas, figura) não precisa saber qual é a versão.
VERSOES <- c(especie_genero  = "frugívoro espécie x planta gênero (ATLANTIC-frugivory)",
             especie_especie = "frugívoro espécie x planta espécie (ATLANTIC-frugivory + NeoFrugivory + Fricke)")
ROTULO_PLANTA <- c(especie_genero = "planta (gênero)", especie_especie = "planta (espécie)")

ler_interacoes_versoes <- function(fontes_especie = c("atfrug", "neo", "fricke")) {
  list(especie_genero  = ler_interacoes() %>% rename(planta = planta_genero),
       especie_especie = ler_interacoes_especie(fontes_especie))
}

rede_site_versao <- function(int, versao, com, locs) {
  plantas <- switch(versao,
                    especie_genero  = plantas_site(com, locs),
                    especie_especie = plantas_especie_site(com, locs),
                    stop("versão desconhecida: ", versao))
  int %>%
    filter(frug %in% frugivoros_site(com, locs), planta %in% plantas) %>%
    distinct(frug, planta, .keep_all = TRUE)
}

# ------------------------------------------------------------
# Métricas e comparação "com vs sem"
# ------------------------------------------------------------
# Linhas = frugívoros, colunas = plantas (como no 04). Em bipartite,
# linhas são o nível "lower": participant = "lower" remove frugívoros e
# conta plantas que ficam sem nenhum parceiro (ext.higher).
# Ordem de remoção aleatória (nrep réplicas): por grau, a espécie
# retirada (em geral generalista) sairia primeiro e mascararia o efeito.
metricas_rede <- function(B, nrep_rob = 50) {
  B <- B[rowSums(B) > 0, colSums(B) > 0, drop = FALSE]
  if (min(dim(B)) < 2) return(NULL)
  c(n_frugivoros = nrow(B),
    plantas_com_dispersor = ncol(B),
    n_links = sum(B),
    conectancia = sum(B) / prod(dim(B)),
    NODF = unname(bipartite::networklevel(B, index = "NODF")),
    robustez_plantas = bipartite::robustness(
      bipartite::second.extinct(B, participant = "lower", method = "random", nrep = nrep_rob)))
}
# Atenção à leitura da robustez: ela é calculada sobre as plantas que
# estão na rede. Tirar uma espécie que é a única dispersora de algumas
# plantas tira essas plantas da rede, o que pode até AUMENTAR a robustez
# média. Por isso a perda de plantas aparece à parte
# (plantas_com_dispersor e a lista de plantas órfãs).

# Compara a rede B com ela mesma sem `remover`. Nulo (como em Mittelman
# et al. 2022): remove k frugívoros sorteados de `pool`, com k = nº de
# espécies de `remover` que estão em B.
#   delta = métrica(com) - métrica(sem)
#   z     = (delta_obs - média(delta_nulo)) / dp(delta_nulo)
#   p_nulo_maior_igual = proporção dos nulos com delta >= observado
comparar_remocao <- function(B, remover, pool = setdiff(rownames(B), remover),
                             n_nulos = 100, nrep_rob = 50, rotulo = "") {
  remover <- intersect(rownames(B), remover)
  k <- length(remover)
  if (k == 0) { message(rotulo, ": nenhuma espécie a remover está na rede"); return(NULL) }
  m_com <- metricas_rede(B, nrep_rob)
  m_sem <- metricas_rede(B[!rownames(B) %in% remover, , drop = FALSE], nrep_rob)
  obs   <- m_com - m_sem
  pool  <- intersect(pool, rownames(B))
  if (n_nulos > 0 && length(pool) >= k) {
    nul <- t(replicate(n_nulos, {
      x <- sample(pool, k)
      m_com - metricas_rede(B[!rownames(B) %in% x, , drop = FALSE], nrep_rob)
    }))
    media <- colMeans(nul); dp <- apply(nul, 2, sd)
    p <- colMeans(sweep(nul, 2, obs, ">="))
  } else {
    if (n_nulos > 0) message(rotulo, ": pool do nulo (", length(pool), ") menor que k (", k, ") — sem nulo")
    media <- dp <- p <- rep(NA_real_, length(obs))
  }
  orfas <- setdiff(colnames(B)[colSums(B) > 0],
                   colnames(B)[colSums(B[!rownames(B) %in% remover, , drop = FALSE]) > 0])
  tibble(cenario = rotulo, k_removidas = k, metrica = names(obs),
         com = m_com, sem = m_sem, delta = obs,
         delta_nulo_media = media, delta_nulo_dp = dp,
         z = ifelse(dp > 0, (obs - media) / dp, NA_real_), p_nulo_maior_igual = p,
         plantas_orfas = paste(sort(orfas), collapse = "; "))
}

# ------------------------------------------------------------
# Figura: rede "com" e "sem" lado a lado, mesma posição dos nós
# ------------------------------------------------------------
# Layout Fruchterman-Reingold (como no 04) calculado na rede "com"; no
# painel "sem" os nós ficam no mesmo lugar, as espécies destacadas e seus
# links somem, e as plantas que ficam sem nenhum dispersor aparecem como
# círculos vazios na cor do destaque.
plot_com_sem <- function(el, destaque, titulo, rotulo_com, rotulo_sem,
                         rotulo_destaque, cor_destaque = "#e63946",
                         rotular = TRUE, seed = 1, rotulo_planta = NULL) {
  # aceita as duas versões de rede: coluna `planta` (espécie ou gênero) ou planta_genero
  if (!"planta" %in% names(el)) el <- rename(el, planta = planta_genero)
  if (is.null(rotulo_planta)) rotulo_planta <- "planta"
  el <- distinct(el, frug, planta)
  g <- graph_from_data_frame(el, directed = FALSE)
  set.seed(seed)
  lay <- layout_with_fr(g)
  nos <- tibble(nome = V(g)$name, x = lay[, 1], y = lay[, 2]) %>%
    mutate(tipo = case_when(nome %in% destaque          ~ rotulo_destaque,
                            nome %in% el$planta         ~ rotulo_planta,
                            TRUE                        ~ "frugívoro"))
  arestas <- el %>%
    left_join(select(nos, frug = nome, x, y), by = "frug") %>%
    left_join(select(nos, planta = nome, xend = x, yend = y), by = "planta") %>%
    mutate(destacada = frug %in% destaque)

  sobram <- el %>% filter(!frug %in% destaque)
  orfas  <- setdiff(el$planta, sobram$planta)
  lv <- c(rotulo_com, rotulo_sem)

  a <- bind_rows(mutate(arestas, painel = rotulo_com),
                 mutate(filter(arestas, !destacada), painel = rotulo_sem)) %>%
    mutate(painel = factor(painel, lv)) %>% arrange(destacada)
  n <- bind_rows(mutate(nos, painel = rotulo_com),
                 nos %>% filter(nome %in% c(sobram$frug, sobram$planta)) %>% mutate(painel = rotulo_sem),
                 nos %>% filter(nome %in% orfas) %>%
                   mutate(painel = rotulo_sem, tipo = "planta sem dispersor")) %>%
    mutate(painel = factor(painel, lv)) %>%
    arrange(tipo %in% c(rotulo_destaque, "planta sem dispersor"))   # destaque desenhado por cima

  cores  <- setNames(c("grey45", "#2c7a4b", cor_destaque, cor_destaque),
                     c("frugívoro", rotulo_planta, rotulo_destaque, "planta sem dispersor"))
  formas <- setNames(c(16, 15, 16, 1), names(cores))
  tam    <- setNames(c(1.6, 1.4, 3.5, 2.2), names(cores))

  p <- ggplot() +
    geom_segment(data = a, aes(x, y, xend = xend, yend = yend, alpha = destacada),
                 colour = ifelse(a$destacada, cor_destaque, "grey70"),
                 linewidth = 0.25, show.legend = FALSE) +
    scale_alpha_manual(values = c(`FALSE` = 0.25, `TRUE` = 0.55)) +
    geom_point(data = n, aes(x, y, colour = tipo, shape = tipo, size = tipo), stroke = 0.8) +
    scale_colour_manual(values = cores, name = NULL) +
    scale_shape_manual(values = formas, name = NULL) +
    scale_size_manual(values = tam, name = NULL) +
    facet_wrap(~ painel) +
    coord_equal() +
    theme_void() +
    theme(legend.position = "bottom", strip.text = element_text(size = 12, face = "bold"),
          plot.title = element_text(hjust = 0.5)) +
    labs(title = titulo)
  if (rotular) {
    rot <- filter(n, tipo == rotulo_destaque, painel == rotulo_com)
    p <- p + if (requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_label_repel(data = rot, aes(x, y, label = nome), size = 2.8, fontface = "italic",
                                colour = cor_destaque, label.size = 0, fill = alpha("white", 0.85),
                                min.segment.length = 0, box.padding = 0.6, max.overlaps = Inf, seed = seed)
    } else {
      geom_label(data = rot, aes(x, y, label = nome), size = 2.6, fontface = "italic",
                 colour = cor_destaque, label.size = 0, alpha = 0.8, vjust = -0.6)
    }
  }
  p
}

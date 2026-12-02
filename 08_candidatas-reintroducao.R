#################################################################
######## 08 — Candidatas à reintrodução no PNT ##################
#################################################################
# Para cada espécie da lista de candidatas, nas DUAS versões de rede
# (ver VERSOES em R/funcoes_redes.R; coluna `versao` nas saídas):
#   especie_genero  = planta no nível de GÊNERO, interações só do
#                     ATLANTIC-frugivory
#   especie_especie = planta no nível de ESPÉCIE, interações do
#                     ATLANTIC-frugivory + NeoFrugivory + Fricke et al. 2022
#
#  a) crédito de interações ecológicas: conceito de Genes et al. 2017
#     (Ecology and Evolution 7:1892-1897, doi:10.1002/ece3.2746) — nº de
#     interações que podem ser restauradas na área pela reintrodução =
#     nº de plantas (gêneros ou espécies) registradas no PNT que a espécie
#     consome em qualquer lugar das fontes. Aqui entra só o crédito total
#     (potencial); a taxa com que ele é "descontado" no tempo (tempo de
#     religação) depende de abundância e não é estimada; candidatas sem
#     nenhum registro ficam com a = 0;
#  b) interações únicas: dessas plantas, quantas NÃO têm nenhum
#     dispersor na rede atual do PNT (sem a própria candidata) — i.e.,
#     plantas que só ela passaria a dispersar;
#  c) contribuição funcional: framework de Landim et al. 2024
#     (Restoration Ecology, doi:10.1111/rec.14151) — Y_i(θ) e amplitude.
#     Ver seção 2 para o que muda entre as versões.
#
# A lista é lida de ARQ_CANDIDATAS; pra uma lista nova é só trocar o
# arquivo (colunas: nome científico na 1ª, nome comum na 2ª).
#
# Saídas: outputs/08_candidatas_limpas.csv
#         outputs/08_contribuicao_candidatas.csv   (a, b, c por espécie e versão)
#         outputs/08_landim_Y_theta.csv            (Y para θ = 1..20, por versão)
#         outputs/08_landim_validacao.csv          (só versão gênero = artigo)
#         figures/08_landim_Y_theta.png            (por versão; θ = 1-20 e zoom em θ baixo)

source("R/funcoes_redes.R")

ARQ_CANDIDATAS <- "data/candidatas_reintroducao_workshop.csv"

# ============================================================
# 0. Lista de candidatas
# ============================================================

cand_raw <- read_csv(ARQ_CANDIDATAS, show_col_types = FALSE, col_types = cols(.default = "c"))
names(cand_raw)[1:2] <- c("nome_original", "nome_comum")

# Correções da lista do workshop: grafia, duplicatas (Bradypus torquatus
# e cateto aparecem duas vezes) e a linha da cutia, que veio com as
# colunas trocadas. As linhas depois da 46ª são anotações, não espécies.
correcoes <- c(
  "Amazona hodochoryta"      = "Amazona rhodocorytha",
  "Brachyteles arachinoides" = "Brachyteles arachnoides",
  "Pecari tacaju"            = "Pecari tajacu",
  "Pyrrhyra cruentata"       = "Pyrrhura cruentata",
  "Brdypus variegatus"       = "Bradypus variegatus",
  "Dasypus septensinctus"    = "Dasypus septemcinctus",
  "Leopardus wieddi"         = "Leopardus wiedii",
  "Procyon cancrivorous"     = "Procyon cancrivorus",
  "Mazama amaricana"         = "Mazama americana",
  "Puma yagouaroundi"        = "Herpailurus yagouaroundi",
  "Cutia"                    = "Dasyprocta leporina"
)

candidatas <- cand_raw %>%
  mutate(nome_original = str_squish(nome_original),
         nome_comum = if_else(nome_original == "Cutia", "cutia", nome_comum),
         nome_lista = coalesce(unname(correcoes[nome_original]), nome_original)) %>%
  filter(!str_detect(nome_lista, " sp\\.?$")) %>%      # Conepatus sp.: sem espécie, sem como cruzar
  mutate(nome = padronizar_animais(nome_lista)) %>%
  distinct(nome, .keep_all = TRUE) %>%
  select(nome, nome_lista, nome_comum, any_of(c("Ordem de Prioridade", "Observações")))
write_csv(candidatas, "outputs/08_candidatas_limpas.csv")

# Já reintroduzidas no PNT (mesma lista do script 06, sem o jabuti)
reintroduzidas <- padronizar_animais(c("Ramphastos vitellinus", "Dasyprocta leporina",
                                       "Alouatta guariba"))

com  <- ler_comunidades()
ints <- ler_interacoes_versoes()   # list(especie_genero, especie_especie); coluna `planta`
pnt  <- sites$inside_pnt
frug_pnt <- frugivoros_site(com, pnt)
plantas_pnt <- list(especie_genero  = plantas_site(com, pnt),
                    especie_especie = plantas_especie_site(com, pnt))

# Rede atual do PNT em cada versão (comunidades + interações da versão;
# as reintroduzidas entram se estiverem registradas no PNT)
rede_atual <- imap(ints, ~ rede_site_versao(.x, .y, com, pnt))

# De onde vêm as interações de uma espécie (versão espécie: as 3 fontes)
fontes_de <- function(dieta, v) {
  if (!nrow(dieta)) return(NA_character_)
  if (v == "especie_genero") return("ATLANTIC-frugivory")
  paste(c("ATLANTIC-frugivory", "NeoFrugivory", "Fricke et al. 2022")[
    c(any(dieta$em_atfrug), any(dieta$em_neo), any(dieta$em_fricke))], collapse = " + ")
}

# ============================================================
# 1. (a) interações potenciais e (b) interações únicas
# ============================================================
# n_plantas_dieta_total: plantas (gêneros ou espécies) na dieta em
#   qualquer lugar, não só no PNT
# n_estudos (só versão gênero; o ATLANTIC-frugivory tem nº de estudos):
#   espécies muito estudadas acumulam mais interações registradas só por
#   isso — ler (a) à luz disto
ab <- imap_dfr(ints, function(int, v) {
  candidatas %>%
    mutate(versao = v, .before = 1,
           tab = map(nome, function(sp) {
             dieta  <- int %>% filter(frug == sp)
             pot    <- dieta %>% filter(planta %in% plantas_pnt[[v]])
             # rede de referência SEM a própria candidata: pra quem já está
             # no PNT, (b) vira "plantas que hoje só ela dispersa"
             outros <- rede_atual[[v]] %>% filter(frug != sp)
             unicas <- setdiff(pot$planta, outros$planta)
             tibble(fonte_interacoes = fontes_de(dieta, v),
                    n_plantas_dieta_total = n_distinct(dieta$planta),
                    a_interacoes_potenciais = n_distinct(pot$planta),
                    b_interacoes_unicas     = length(unicas),
                    b_prop_unicas = ifelse(nrow(pot) > 0, length(unicas) / n_distinct(pot$planta), NA_real_),
                    plantas_unicas = paste(sort(unicas), collapse = "; "),
                    n_estudos = if (v == "especie_genero" && nrow(dieta)) max(dieta$n_estudos_frug)
                                else if (v == "especie_genero") 0L else NA_integer_)
           })) %>%
    unnest(tab)
}) %>%
  mutate(registrada_pnt = nome %in% frug_pnt,
         ja_reintroduzida = nome %in% reintroduzidas)

cat("\nSem nenhuma interação registrada (fora do atlantic, neofrug e Fricke):\n")
print(ab %>% filter(a_interacoes_potenciais == 0) %>% select(versao, nome, nome_comum, n_plantas_dieta_total), n = Inf)

# ============================================================
# 2. (c) Contribuição funcional — Landim et al. 2024
# ============================================================
# Dados do PNT do repositório do artigo, em data/landim2024/:
#   PlantTraitsPNT.csv — comunidade de recursos (plantas do PNT + atributos)
#   ConsumersPNT.csv   — consumidor x espécie de planta do PNT cujo GÊNERO
#                        está na dieta do consumidor no ATLANTIC-frugivory
#                        (modelo "filogenético" de Mittelman et al. 2022),
#                        com os grupos (TYPE) usados no artigo.
# A candidata entra do mesmo jeito: candidata x espécies do PNT nos
# gêneros da sua dieta.
#
# Versão espécie x espécie: os atributos já são por espécie de planta,
# então a candidata entra com as espécies do PlantTraitsPNT que estão na
# sua dieta no nível de ESPÉCIE (3 fontes), não com todas as espécies dos
# gêneros. Para a comparação ser justa, a comunidade de consumidores (C)
# é refeita do mesmo jeito: cada consumidor do ConsumersPNT (mesmos
# grupos TYPE do artigo) recebe as espécies de planta da sua dieta no
# nível de espécie. A validação contra o artigo (2.1) só faz sentido na
# versão gênero, que é a do artigo.
#
# Equações (numeração do artigo):
#   C   = nicho da comunidade de consumidores: soma das TPDs dos grupos,
#         pesadas pelo nº de espécies do grupo
#   T_i = C + S_i                                (Eq. 2)
#   O_i = S_i / T_i                              (Eq. 3)
#   R   = nicho funcional da comunidade de plantas (Eq. 4)
#   Y_i(θ) = ( ∫ O_i(x)^θ R(x) dx )^(1/θ)        (Eq. 5)
#   A_i = vol{S_i > 0 e R > 0} / vol{R > 0}      (Eq. 6, ver amplitude())
# Atributos: comprimento e diâmetro do fruto e diâmetro da semente
# (comprimento da semente fica fora, r = 0.9 — Supplement S5).
#
# Diferenças em relação ao código do repositório do artigo, que tem
# bugs (`pe()` é chamada mas a função definida é `pe.v`; `comprimento`
# não existe; os Kdes da 1ª seção usam `kde.G1` em vez de `kde.Sp`):
#   - grupos e pesos calculados dos dados, não digitados;
#   - bugio e cutia entram na comunidade ATUAL (já reintroduzidos);
#   - amplitude reportada de dois jeitos (ver amplitude()).

TRAITS <- c("Fruit_length", "Fruit_diameter", "Seed_diameter")
GRID   <- c(61, 87, 84)          # mesmos valores do artigo
THETAS <- 1:20
MIN_PONTOS <- 10                 # mínimo de plantas com atributos pra estimar uma TPD 3D

plantas_tr <- read_csv("data/landim2024/PlantTraitsPNT.csv", show_col_types = FALSE) %>%
  mutate(genero = genero(Esp),
         especie = binomio(padronizar_plantas(Esp)))   # mesmo padrão das interações
cons <- read_csv("data/landim2024/ConsumersPNT.csv", show_col_types = FALSE,
                 col_types = cols(.default = "c")) %>%
  mutate(across(all_of(TRAITS), as.numeric)) %>%
  filter(!is.na(CONSUMER), !is.na(TYPE))

pl   <- plantas_tr %>% select(all_of(TRAITS)) %>% na.omit() %>% as.data.frame()
XMAX <- apply(pl, 2, max)
VOL  <- prod(XMAX / GRID)        # volume de uma célula, como no artigo

# TPD no grid da comunidade de recursos, normalizada pra integral = 1
tpd <- function(x) {
  x <- as.data.frame(na.omit(x[, TRAITS]))
  if (nrow(x) < MIN_PONTOS) return(NULL)
  # binned = FALSE também no Hpi(): o padrão do ks usa uma aproximação em grade
  # quando n > 1000 (grupos grandes, como Passeriformes), que com pontos
  # repetidos (par consumidor x planta repete os atributos da planta) falhou
  # numericamente no ks 1.15.3 (largura de banda ~1e77, densidade achatada).
  H <- Hpi(x, binned = FALSE)
  # trava: desvio-padrão do kernel maior que o intervalo dos dados = estimador falhou
  if (any(sqrt(diag(H)) > XMAX)) stop("Hpi() devolveu largura de banda absurda (n = ", nrow(x), "); veja o comentário em tpd().")
  k <- kde(x = x, H = H, gridsize = GRID, xmin = c(0, 0, 0), xmax = XMAX, binned = FALSE)
  k$estimate / (sum(k$estimate) * VOL)
}
R_tpd <- tpd(pl)

Y_theta <- function(S, Cc, thetas = THETAS) {
  Tt <- Cc + S
  ok <- Tt > 0
  O  <- S[ok] / Tt[ok]
  map_dbl(thetas, ~ (sum(O^.x * R_tpd[ok]) * VOL)^(1 / .x))
}

amplitude <- function(S, massa = NULL) {
  # Eq. 6 com a interseção com R no numerador: ao pé da letra
  # (vol{S>0}/vol{R>0}) passa de 1 quando a TPD da espécie tem banda larga
  # e a de R tem zeros numéricos nas bordas (a cutia dava 7.8).
  if (is.null(massa)) return(sum(S > 0 & R_tpd > 0) / sum(R_tpd > 0))
  # Com kernel gaussiano S > 0 em quase todo o grid (caudas minúsculas),
  # então a versão literal tende a ~1 pra quem tem poucos pontos.
  # Alternativa: região de maior densidade (HDR) que contém `massa` da
  # probabilidade, intersectada com a HDR de R.
  hdr <- function(f) {
    o <- sort(as.vector(f), decreasing = TRUE)
    f >= o[which(cumsum(o) * VOL >= massa)[1]]
  }
  hR <- hdr(R_tpd)
  sum(hdr(S) & hR) / sum(hR)
}

# Plantas do PlantTraitsPNT (com atributos) na dieta de uma espécie
linhas_dieta <- function(sp, v) {
  pl_sp <- unique(ints[[v]]$planta[ints[[v]]$frug == sp])
  if (v == "especie_genero") filter(plantas_tr, genero %in% pl_sp) %>% select(all_of(TRAITS))
  else filter(plantas_tr, especie %in% pl_sp) %>% select(all_of(TRAITS))
}

# Comunidade de consumidores por versão: gênero = ConsumersPNT como
# publicado; espécie = mesmos consumidores e grupos, plantas refeitas
cons_versao <- list(
  especie_genero  = cons,
  especie_especie = cons %>%
    distinct(CONSUMER, TYPE) %>%
    mutate(linhas = map(padronizar_animais(CONSUMER), ~ linhas_dieta(.x, "especie_especie"))) %>%
    unnest(linhas)
)

montar_comunidade <- function(cs) {
  grupos <- cs %>% group_by(TYPE) %>% summarise(n_spp = n_distinct(CONSUMER), .groups = "drop")
  tpds   <- map(set_names(grupos$TYPE), ~ tpd(filter(cs, TYPE == .x)))
  grupos$tem_tpd <- !map_lgl(tpds, is.null)
  list(grupos = grupos, tpd = tpds)
}
comunidades_C <- map(cons_versao, montar_comunidade)
iwalk(comunidades_C, ~ { cat("\nGrupos da comunidade de consumidores —", .y, "\n"); print(.x$grupos) })

soma_comunidade <- function(v, excluir = character(0)) {
  cc <- comunidades_C[[v]]
  g  <- cc$grupos %>% filter(tem_tpd, !TYPE %in% excluir)
  Reduce(`+`, map2(g$TYPE, g$n_spp, ~ .y * cc$tpd[[.x]]))
}
tpd_grupos <- comunidades_C$especie_genero$tpd   # validação usa a versão do artigo

# ---- 2.1 Validação: reproduzir o caso de estudo do artigo ----
# Artigo: cutia > bugio em todo θ; A_cutia = 0.99, A_bugio = 0.44
C_pre <- soma_comunidade("especie_genero", excluir = c("Alouatta guariba", "Dasyprocta leporina"))
validacao <- map_dfr(c("Alouatta guariba", "Dasyprocta leporina"), function(sp) {
  y <- Y_theta(tpd_grupos[[sp]], C_pre)
  tibble(especie = sp, Y_theta1 = y[1], Y_theta5 = y[5], Y_theta20 = y[20],
         A_literal = amplitude(tpd_grupos[[sp]]))
})
cat("\nValidação (artigo: cutia > bugio em todo θ; A_cutia = 0.99, A_bugio = 0.44):\n")
print(validacao)

# ---- 2.2 Candidatas contra a comunidade atual, por versão ----
c_res <- map_dfr(names(ints), function(v) {
  alvo <- ab %>% filter(versao == v, a_interacoes_potenciais > 0) %>% pull(nome)
  map_dfr(alvo, function(sp) {
    x <- linhas_dieta(sp, v)
    S <- tpd(x)
    base <- tibble(versao = v, nome = sp, n_plantas_pnt_com_atributos = nrow(na.omit(x)))
    if (is.null(S)) return(base)
    # se a candidata já é um grupo da comunidade (bugio, cutia), ela sai
    # de C pra não competir com ela mesma
    Cc <- soma_comunidade(v, excluir = sp)
    y  <- Y_theta(S, Cc)
    base %>% mutate(c_Y_theta1 = y[1], c_Y_theta10 = y[10], c_Y_theta20 = y[20],
                    c_inclinacao_Y = y[20] - y[1],
                    c_amplitude_literal = amplitude(S),
                    c_amplitude_hdr95 = amplitude(S, massa = 0.95),
                    Y = list(tibble(theta = THETAS, Y = y)))
  })
})
sem_tpd <- c_res %>% filter(is.na(c_Y_theta1))
if (nrow(sem_tpd)) message("Menos de ", MIN_PONTOS, " plantas do PNT com atributos — sem (c): ",
                           paste0(sem_tpd$nome, " [", sem_tpd$versao, "]", collapse = ", "))

Y_tab <- c_res %>% filter(!is.na(c_Y_theta1)) %>% select(versao, nome, Y) %>% unnest(Y)
write_csv(Y_tab, "outputs/08_landim_Y_theta.csv")

# ============================================================
# 3. Tabela final
# ============================================================
contribuicao <- ab %>%
  left_join(select(c_res, -any_of("Y")), by = c("versao", "nome")) %>%
  mutate(nota = case_when(
    ja_reintroduzida ~ "já reintroduzida no PNT: (b) = plantas que hoje só ela dispersa",
    registrada_pnt   ~ "já registrada no PNT: (b) = plantas que hoje só ela dispersa",
    nome == "Callithrix jacchus" ~ "exótica invasora no RJ — conferir por que está na lista",
    str_detect(nome, "^(Ara|Amazona|Pyrrhura) ") ~ "psitacídeo: muitas vezes predador de semente, não dispersor",
    TRUE ~ NA_character_)) %>%
  arrange(versao, desc(b_interacoes_unicas), desc(a_interacoes_potenciais))
# Nota: pra quem já é parte de um grupo agregado do ConsumersPNT (ex.:
# macaco-prego em "Primates"), não dá pra tirar a espécie de C; o (c)
# dela subestima a contribuição.

print(contribuicao %>% select(versao, nome, registrada_pnt, a_interacoes_potenciais, b_interacoes_unicas,
                              c_Y_theta1, c_Y_theta20, c_amplitude_hdr95, fonte_interacoes),
      n = Inf, width = Inf)
write_csv(contribuicao, "outputs/08_contribuicao_candidatas.csv")

# Figura: Y(θ) por candidata (Fig. 2 do artigo).
# Colunas: à esquerda θ = 1..20; à direita zoom em θ baixo (eixo y próprio).
# Linhas: uma por versão de rede. Cor + tipo de traço identificam a ESPÉCIE e são
# os mesmos em todos os painéis: 8 cores em ordem fixa (paleta categórica
# validada, claro) e traço cheio nas 8 primeiras espécies / tracejado nas
# seguintes (codificação composta; passa de 16 espécies, acrescente cores).
THETA_ZOOM <- 3   # o zoom vai de θ = 1 até este valor

if (nrow(Y_tab)) {
  PALETA <- c("#257de0", "#f47230", "#00b894", "#f2a600",
              "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
  spp <- sort(unique(Y_tab$nome))                       # ordem fixa: alfabética
  if (length(spp) > 2 * length(PALETA))
    warning("Mais de ", 2 * length(PALETA), " espécies na figura: cores/traços vão se repetir.")
  estilo <- tibble(nome = spp,
                   cor   = PALETA[(seq_along(spp) - 1) %% length(PALETA) + 1],
                   traco = ifelse(seq_along(spp) <= length(PALETA), "solid", "dashed"))

  esc <- c(paste0("θ = 1 a ", max(THETAS)), paste0("zoom em θ baixo (1 a ", THETA_ZOOM, ")"))
  Y_fig <- bind_rows(mutate(Y_tab, escopo = esc[1]),
                     mutate(filter(Y_tab, theta <= THETA_ZOOM), escopo = esc[2])) %>%
    mutate(faceta = factor(paste(VERSOES[versao], escopo, sep = "\n"),
                           levels = as.vector(t(outer(VERSOES, esc, paste, sep = "\n")))))
  breaks_inteiros <- function(l) { b <- pretty(l); b[b == round(b)] }

  p <- ggplot(Y_fig, aes(theta, Y, colour = nome, linetype = nome)) +
    geom_line(linewidth = 0.8) +
    geom_point(data = filter(Y_fig, escopo == esc[2]), size = 1.8) +
    facet_wrap(~ faceta, ncol = 2, scales = "free") +
    scale_colour_manual(values = setNames(estilo$cor, estilo$nome), name = NULL) +
    scale_linetype_manual(values = setNames(estilo$traco, estilo$nome), name = NULL) +
    scale_x_continuous(breaks = breaks_inteiros) +
    labs(x = expression(theta), y = expression(Y[i](theta)),
         title = "Contribuição funcional potencial das candidatas no PNT (Landim et al. 2024)",
         subtitle = "Cor e traço identificam a espécie (iguais em todos os painéis)") +
    theme_minimal(base_size = 10) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
          strip.text = element_text(size = 8.5, hjust = 0),
          legend.text = element_text(face = "italic", size = 8.5),
          legend.key.width = grid::unit(1.6, "cm"))
  ggsave("figures/08_landim_Y_theta.png", p, width = 13, height = 10, dpi = 300, bg = "white")
}


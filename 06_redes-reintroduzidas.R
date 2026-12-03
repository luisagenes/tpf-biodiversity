#################################################################
######## 06 — Rede do PNT com e sem as espécies reintroduzidas ##
#################################################################
# Rede de frugivoria do Parque Nacional da Tijuca COM as espécies
# reintroduzidas (destacadas na figura) e SEM elas, nas DUAS versões
# de rede (ver VERSOES em R/funcoes_redes.R):
#   especie_genero  = frugívoro espécie x planta gênero,
#                     interações só do ATLANTIC-frugivory
#   especie_especie = frugívoro espécie x planta espécie, interações do
#                     ATLANTIC-frugivory + NeoFrugivory + Fricke et al. 2022
# Nas duas, só entram espécies registradas no PNT.
#
# Reintroduzidas = as analisadas em Mittelman et al. 2022
# (Ecography, doi:10.1111/ecog.05838), incluindo o jabuti. O jabuti fica
# na lista, mas não entra na rede: comunidades não tem répteis (só aves,
# mamíferos e plantas), e ninguém é forçado a entrar. Ele aparece só em
# `presenca` (na_rede = FALSE, com aviso) e com n_links = 0 na tabela de
# contribuição; não conta no k do nulo nem muda as métricas.
#
# Nulo (como no artigo): remover k frugívoros NÃO reintroduzidos
# sorteados ao acaso, com k = nº de reintroduzidas que estão na rede.
# z > 0 = as reintroduzidas mudam a rede mais do que k espécies quaisquer.
#
# Saídas (uma linha / um arquivo por versão; coluna `versao`):
#   outputs/06_metricas_com_sem_reintroduzidas.csv
#   outputs/06_contribuicao_por_reintroduzida.csv
#   outputs/06_rede_pnt_com_reintroduzidas_<versao>.csv (lista de links)
#   figures/06_rede_pnt_reintroduzidas_<versao>.png / .pdf

source("R/funcoes_redes.R")
set.seed(42)
N_NULOS <- 100   # o artigo usou 100

reintroduzidas <- tribble(
  ~nome,                      ~nome_comum,
  "Ramphastos vitellinus",    "tucano-de-bico-preto (R. v. ariel)",
  "Dasyprocta leporina",      "cutia",
  "Alouatta guariba",         "bugio-ruivo",
  "Chelonoidis denticulatus", "jabuti",
  "Ara ararauna",             "arara caninde"
) %>%
  # se o GBIF não achar o nome, mantém o original (em vez de virar NA)
  mutate(nome = coalesce(padronizar_animais(nome), nome))

com <- ler_comunidades()

ints <- ler_interacoes_versoes()   # list(especie_genero, especie_especie)

# Quais sites entram na rede?
pnt <- sites$inside_pnt # para rede apenas com PNT
rio <- sites$rio_total # para todo o rio, dentro e fora de uc

# ------------------------------------------------------------
# 1. Redes COM reintroduzidas (uma por versão)
# ------------------------------------------------------------
redes <- imap(ints, ~ rede_site_versao(.x, .y, com, pnt))

# Checando se as reintroduzidas estao presentes nas redes:
presenca <- imap_dfr(redes, function(el, v) {
  reintroduzidas %>%
    mutate(versao = v,
           registrada_site = nome %in% frugivoros_site(com, pnt),
           na_rede = nome %in% el$frug)
})
print(presenca)
fora <- filter(presenca, !na_rede)
if (nrow(fora))
  warning("Fora da rede (sem registro no PNT ou sem interação com plantas do PNT): ",
          paste(fora$nome, " [", fora$versao, "]", sep = "", collapse = ", "), call. = FALSE)

iwalk(redes, ~ write_csv(.x %>% mutate(reintroduzida = frug %in% reintroduzidas$nome),
                         paste0("outputs/06_rede_pnt_com_reintroduzidas_", .y, ".csv")))

# ------------------------------------------------------------
# 2. Métricas com vs sem (todas juntas e cada uma sozinha), por versão
# ------------------------------------------------------------
# Pra ver o efeito das especies reintroduzidas na rede, a gnt compara as metricas
# com e sem essas especies. Para saber se essa diferenca (metrica_com - metrica_sem)
# eh maior do que a esperada pela perda de qqr especie (ou conjunto de especies),
# a gnt constroi um modelo nulo (igual a Mittelman et al. 2022), onde removemos k
# especies sorteadas ao acaso (e nao reintroduzidas) - sendo k o numero de reintroduzidas
# na rede. Fazemos isso 100 vezes e comparamos a diferenca observada com essa distribuicao
# (obtida atraves das 100 repeticoes) por meio de um escore z, onde z = (diferenca observada
# - a media das diferencas das repeticoes nulas)/ desvio padrao das diferencas nulas.
# Depois, calculamos o valor de p, definido como a proporcao das 100 remocoes aleatorias
# em que a diferenca do nulo foi igual ou maior do que a diferenca observada. Valores
# pequenos de p indicam que remover especies ao acaso raramente altera a metrica
# tanto quaanto remover as reintroduzidas. Enquanto z diz a distancia, i.e.,
# quantos desvios padrao a diferenca observada esta da media dos nulos, p diz
# a raridade, em que fracao dos sroteios o nulo foi tao grande quanto o observado.
cenarios <- c(list(todas = reintroduzidas$nome),
              set_names(as.list(reintroduzidas$nome), reintroduzidas$nome))

metricas <- imap_dfr(redes, function(el, v) {
  B <- para_matriz(el)
  outras <- setdiff(rownames(B), reintroduzidas$nome)
  imap_dfr(cenarios, ~ comparar_remocao(B, remover = .x, pool = outras,
                                        n_nulos = N_NULOS, rotulo = .y)) %>%
    mutate(versao = v, .before = 1)
}, .progress = TRUE)
print(metricas %>% select(versao, cenario, metrica, com, sem, delta, z, p_nulo_maior_igual),
      n = Inf, width = Inf)
write_csv(metricas, "outputs/06_metricas_com_sem_reintroduzidas_pnt.csv")

# ------------------------------------------------------------
# 3. Contribuição de cada reintroduzida, por versão
# ------------------------------------------------------------
# n_links: plantas (gêneros ou espécies, conforme a versão) com
#   que a espécie interage
# exclusivas_sozinha: plantas dispersas SÓ por essa espécie na rede
# exclusivas_reintroduzidas: plantas dispersas só por reintroduzidas
#   (por qualquer uma delas, mas por nenhum frugívoro "original")
contribuicao <- imap_dfr(redes, function(el, v) {
  disp_por_planta <- el %>% group_by(planta) %>%
    summarise(n_disp = n(), so_reintro = all(frug %in% reintroduzidas$nome), .groups = "drop")
  reintroduzidas %>%
    mutate(versao = v, .before = 1,
           tab = map(nome, function(sp) {
             p <- el %>% filter(frug == sp) %>% left_join(disp_por_planta, by = "planta")
             tibble(n_links = nrow(p),
                    exclusivas = sum(p$n_disp == 1),
                    exclusivas_reintroduzidas = sum(p$so_reintro),
                    plantas_exclusivas = paste(sort(p$planta[p$n_disp == 1]), collapse = "; "))
           })) %>%
    unnest(tab)
})
print(contribuicao, width = Inf)
write_csv(contribuicao, "outputs/06_contribuicao_por_reintroduzida_pnt.csv")

n_plantas_comunidade <- c(
  especie_genero  = length(plantas_site(com, pnt)),
  especie_especie = length(plantas_especie_site(com, pnt)))

perda_plantas <- metricas %>%
  filter(metrica == "plantas_com_dispersor") %>%
  transmute(versao, cenario,
            plantas_rede       = com,
            plantas_perdidas   = delta,
            prop_rede          = delta / com,
            z, p_nulo_maior_igual, plantas_orfas)
print(perda_plantas, width = Inf)
write_csv(perda_plantas, "outputs/06_perda_plantas_reintroduzidas_pnt.csv")

# ------------------------------------------------------------
# 4. Figuras (uma por versão)
# ------------------------------------------------------------
iwalk(redes, function(el, v) {
  p <- plot_com_sem(el, destaque = reintroduzidas$nome,
                    titulo = paste0("Rede de frugivoria do Parque Nacional da Tijuca\n", VERSOES[[v]]),
                    rotulo_com = "Com as reintroduzidas", rotulo_sem = "Sem as reintroduzidas",
                    rotulo_destaque = "reintroduzida", rotulo_planta = ROTULO_PLANTA[[v]])
  arq <- paste0("figures/06_rede_pnt_reintroduzidas_", v)
  ggsave(paste0(arq, ".png"), p, width = 14, height = 7.5, dpi = 300, bg = "white")
})


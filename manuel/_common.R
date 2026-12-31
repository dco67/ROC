# ===========================================================================
# _common.R — réglages partagés par tous les chapitres du manuel ROC
#
# Chaque chapitre le charge au début : source("../_common.R")
# Les figures explicatives sont produites ici, en R, sans que le code soit
# montré aux étudiants (echo = FALSE). Les données simulées reproduisent
# exactement celles de l'application (mêmes lois, même graine).
# ===========================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

knitr::opts_chunk$set(
  echo       = FALSE,
  message    = FALSE,
  warning    = FALSE,
  fig.align  = "center",
  out.width  = "90%",
  fig.width  = 7.5,
  fig.height = 4.2,
  # ragg_png pour tous les formats : le périphérique pdf() par défaut de la
  # sortie PDF ne sait pas écrire ≥, →, ≈ (avertissements « mbcsToSbcs »).
  dev        = "ragg_png",
  dpi        = if (knitr::is_latex_output()) 300 else 150
)

options(OutDec = ",")

# ---------------------------------------------------------------------------
# Couleurs : celles de l'application
# ---------------------------------------------------------------------------
pal <- list(
  vp = "#D55E00", fn = "#F3B48C", fp = "#0072B2", vn = "#9DC8E6",
  malades = "#D55E00", sains = "#0072B2",
  se = "#D55E00", sp = "#0072B2", vpp = "#CC79A7", vpn = "#009E73",
  point = "#D55E00", gris = "grey45", texte_malades = "#A04000", texte_sains = "#00507F"
)

theme_manuel <- function(base_size = 12) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "grey95", colour = "grey70"),
      strip.text = element_text(face = "bold"),
      plot.title = element_text(face = "bold", size = base_size + 1),
      legend.position = "top"
    )
}
theme_set(theme_manuel())

# ---------------------------------------------------------------------------
# Nombres à la française (arrondi scolaire, comme l'application)
# ---------------------------------------------------------------------------
arrondi <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5 + 1e-7) / 10^d
fr <- function(x, d = 2) formatC(arrondi(x, d), format = "f", digits = d,
                                 decimal.mark = ",", big.mark = " ")
fr_pct <- function(x, d = 1) paste0(fr(100 * x, d), " %")
axe_virgule <- function(b) formatC(b, format = "f", digits = 2, decimal.mark = ",")
axe_pct <- function(b) paste0(formatC(100 * b, format = "f", digits = 0), " %")

# ---------------------------------------------------------------------------
# Les quatre scénarios de l'application : lois des scores
# ---------------------------------------------------------------------------
scenarios <- list(
  hasard    = list(nom = "Aucun (hasard)", malades = function(n) rbeta(n, 1.5, 4),
                   d_malades = function(x) dbeta(x, 1.5, 4)),
  faible    = list(nom = "Faible", malades = function(n) rbeta(n, 2, 3.2),
                   d_malades = function(x) dbeta(x, 2, 3.2)),
  moyen     = list(nom = "Moyen", malades = function(n) rbeta(n, 2.5, 2.5),
                   d_malades = function(x) dbeta(x, 2.5, 2.5)),
  excellent = list(nom = "Excellent", malades = function(n) 1 - rbeta(n, 1, 3),
                   d_malades = function(x) dbeta(1 - x, 1, 3))
)
d_sains <- function(x) dbeta(x, 1.5, 4)
graine_app <- 124254

# Échantillon de départ de l'application (identique à l'écran)
simuler <- function(scenario = "excellent", n = 1000, tirage = 0) {
  set.seed(graine_app + tirage)
  sc <- scenarios[[scenario]]
  tibble(
    score = c(sc$malades(n), rbeta(n, 1.5, 4)),
    malade = rep(c(TRUE, FALSE), each = n)
  )
}

# Sensibilité et spécificité pour une grille de seuils (positif si score >= t)
taux <- function(d, seuils = round(seq(0, 1, by = 0.01), 2)) {
  pos <- sort(d$score[d$malade]); neg <- sort(d$score[!d$malade])
  tibble(
    seuil = seuils,
    se = 1 - findInterval(seuils, pos, left.open = TRUE) / length(pos),
    sp = findInterval(seuils, neg, left.open = TRUE) / length(neg)
  ) %>% mutate(fpr = 1 - sp, youden = se + sp - 1)
}

# Courbe ROC empirique complète (tous les seuils observés)
roc_empirique <- function(d) {
  o <- order(d$score, decreasing = TRUE)
  tibble(
    fpr = c(0, cumsum(!d$malade[o]) / sum(!d$malade)),
    se  = c(0, cumsum(d$malade[o]) / sum(d$malade))
  )
}

auc_mw <- function(pos, neg) {
  r <- rank(c(pos, neg)); n1 <- length(pos); n0 <- length(neg)
  (sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Effectifs attendus pour 1 000 personnes (mêmes arrondis que l'application)
effectifs <- function(se, sp, p, n = 1000) {
  malades <- arrondi(n * p); sains <- n - malades
  vp <- arrondi(malades * se); fp <- arrondi(sains * (1 - sp))
  list(malades = malades, sains = sains, vp = vp, fn = malades - vp, fp = fp, vn = sains - fp)
}

cout_1000 <- function(fpr, se, p, R) 1000 * ((1 - p) * fpr + p * R * (1 - se))

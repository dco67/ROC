library(shiny)
library(ggplot2)
library(dplyr)
library(yardstick)

theme_set(theme_bw())

# ===========================================================================
# Paramètres de la simulation
# ===========================================================================

# Chaque scénario définit la loi des scores chez les malades et chez les non-malades.
# Le scénario « excellent » reproduit le jeu de données d'origine (AUC ≈ 0,955).
scenarios <- list(
  hasard = list(
    label = "Aucun (hasard), AUC ≈ 0,50",
    malades = function(n) rbeta(n, 1.5, 4),
    sains = function(n) rbeta(n, 1.5, 4)
  ),
  faible = list(
    label = "Faible, AUC ≈ 0,67",
    malades = function(n) rbeta(n, 2, 3.2),
    sains = function(n) rbeta(n, 1.5, 4)
  ),
  moyen = list(
    label = "Moyen, AUC ≈ 0,80",
    malades = function(n) rbeta(n, 2.5, 2.5),
    sains = function(n) rbeta(n, 1.5, 4)
  ),
  excellent = list(
    label = "Excellent, AUC ≈ 0,95",
    malades = function(n) 1 - rbeta(n, 1, 3),
    sains = function(n) rbeta(n, 1.5, 4)
  )
)
scenario_choices <- setNames(names(scenarios), vapply(scenarios, `[[`, "", "label"))

# Réglages de référence utilisés dans le chapitre « Études de cas ». Le menu
# correspondant permet de retrouver les chiffres du manuel sans devoir régler
# les curseurs un à un. Tant qu'un cas est sélectionné, l'échantillon de
# référence (graine de base) est conservé, même si l'utilisateur avait tiré
# auparavant un nouvel échantillon dans son exploration libre.
case_studies <- list(
  libre = list(
    label = "Exploration libre", vocab = "medical"
  ),
  paludisme = list(
    label = "Cas 1 — Paludisme",
    scenario = "excellent", prevalence = 30, cost_ratio = 10, rule = "manual", vocab = "medical",
    focus = "Commencez au seuil manuel de 0,50, puis choisissez chaque règle pour retrouver les lignes du tableau du cas 1."
  ),
  diabete = list(
    label = "Cas 2 — Dépistage du diabète",
    scenario = "moyen", prevalence = 5, cost_ratio = 3, rule = "cost", vocab = "medical",
    focus = "Le seuil de coût minimal est déjà sélectionné : le tableau donne les faux négatifs et les faux positifs; le losange du graphique du bas montre le même optimum."
  ),
  confirmation = list(
    label = "Cas 3 — Test de confirmation",
    scenario = "excellent", prevalence = 40, cost_ratio = 0.25, rule = "cost", vocab = "medical",
    focus = "Le seuil de coût minimal est déjà sélectionné. Comparez-le ensuite à Youden et à la règle de spécificité dans le tableau des conséquences."
  ),
  criminologie = list(
    label = "Cas 4 — Criminologie : soutien après la sortie",
    scenario = "moyen", prevalence = 30, cost_ratio = 4, rule = "cost", vocab = "criminology",
    focus = "Le seuil de coût minimal est déjà sélectionné. Comparez ensuite avec un ratio de 0,50 pour voir comment une mesure restrictive exige un seuil plus élevé."
  ),
  marketing = list(
    label = "Cas 5 — Marketing : cibler une offre",
    scenario = "moyen", prevalence = 5, cost_ratio = 10, rule = "cost", vocab = "marketing",
    focus = "Le seuil de coût minimal est déjà sélectionné. La VPP du tableau répond à : parmi les clients sollicités, combien achèteront?"
  ),
  education = list(
    label = "Cas 6 — Éducation : admission et soutien",
    scenario = "moyen", prevalence = 40, cost_ratio = 1, rule = "cost", vocab = "education",
    focus = "Le seuil de coût minimal est déjà sélectionné. Faites ensuite varier le ratio : le tableau rend visible le compromis institutionnel entre accès et capacité de soutien."
  )
)
case_study_choices <- setNames(names(case_studies), vapply(case_studies, `[[`, "", "label"))

# Les calculs conservent le vocabulaire interne « maladie présente/absente ».
# Cette table ne change que le langage montré à l'utilisateur, selon le contexte.
vocabularies <- list(
  medical = list(
    score_title = "Scores du test selon le diagnostic de référence",
    score_axis = "Score fourni par le test",
    decision_title = "Conséquences du seuil choisi",
    group_positive = "Malades", group_negative = "Non malades",
    sample_positive = "malades", sample_negative = "non-malades",
    action_positive = "Test positif", action_negative = "Test négatif",
    actual_positive = "Malade", actual_negative = "Non malade",
    decision_column = "Test", actual_column = "Statut réel", outcome = "maladie",
    case_labels = c("Vrais positifs" = "Vrais positifs", "Faux négatifs" = "Faux négatifs",
                    "Faux positifs" = "Faux positifs", "Vrais négatifs" = "Vrais négatifs")
  ),
  criminology = list(
    score_title = "Scores de risque selon la récidive observée",
    score_axis = "Score de risque fourni par le modèle",
    decision_title = "Conséquences du seuil choisi",
    group_positive = "Récidive observée", group_negative = "Aucune récidive observée",
    sample_positive = "personnes avec récidive observée", sample_negative = "personnes sans récidive observée",
    action_positive = "Soutien proposé", action_negative = "Soutien non proposé",
    actual_positive = "Récidive", actual_negative = "Aucune récidive",
    decision_column = "Décision", actual_column = "Issue observée", outcome = "récidive",
    case_labels = c("Vrais positifs" = "Soutien + récidive", "Faux négatifs" = "Récidive non repérée",
                    "Faux positifs" = "Soutien sans récidive", "Vrais négatifs" = "Sans soutien ni récidive")
  ),
  marketing = list(
    score_title = "Scores de propension selon l'achat après campagne",
    score_axis = "Score de propension à acheter",
    decision_title = "Conséquences du ciblage choisi",
    group_positive = "Achèteraient", group_negative = "N'achèteraient pas",
    sample_positive = "clients qui achèteraient", sample_negative = "clients qui n'achèteraient pas",
    action_positive = "Client ciblé", action_negative = "Client non ciblé",
    actual_positive = "Achèterait", actual_negative = "N'achèterait pas",
    decision_column = "Campagne", actual_column = "Achat attendu", outcome = "achat",
    case_labels = c("Vrais positifs" = "Ciblé + achat", "Faux négatifs" = "Acheteur non ciblé",
                    "Faux positifs" = "Ciblé sans achat", "Vrais négatifs" = "Non ciblé, sans achat")
  ),
  education = list(
    score_title = "Scores de réussite selon l'issue observée",
    score_axis = "Indice de réussite fourni par le modèle",
    decision_title = "Conséquences du seuil choisi",
    group_positive = "Réussiraient", group_negative = "Ne réussiraient pas",
    sample_positive = "candidats qui réussiraient", sample_negative = "candidats qui ne réussiraient pas",
    action_positive = "Candidat signalé", action_negative = "Candidat non signalé",
    actual_positive = "Réussirait", actual_negative = "Ne réussirait pas",
    decision_column = "Signalement", actual_column = "Réussite attendue", outcome = "réussite",
    case_labels = c("Vrais positifs" = "Signalé + réussite", "Faux négatifs" = "Réussite non repérée",
                    "Faux positifs" = "Signalé sans réussite", "Vrais négatifs" = "Non signalé, sans réussite")
  )
)

# Termes employés dans les textes d'interprétation des onglets. Les noms de groupes
# sont masculins (« malades », « cas de récidive », « acheteurs », « cas de réussite »),
# ce qui permet d'écrire « manqués », « détectés », etc. dans tous les contextes.
vocab_extra <- list(
  medical = list(
    instr = "test", pos = "malades", neg = "non-malades", pos1 = "malade", neg1 = "non-malade",
    event = "la maladie", is_pos1 = "est réellement malade", is_pos_pl = "sont réellement malades",
    tradeoff = "du dépistage", broad_use = "Dépistage", strict_use = "Décision coûteuse ou invasive",
    confirm = "un examen de confirmation", second_check = "un second examen",
    decider = "le clinicien ou le décideur"
  ),
  criminology = list(
    instr = "modèle", pos = "cas de récidive", neg = "cas sans récidive",
    pos1 = "cas de récidive", neg1 = "cas sans récidive",
    event = "la récidive", is_pos1 = "correspond réellement à une récidive",
    is_pos_pl = "correspondent réellement à une récidive",
    tradeoff = "du repérage", broad_use = "Repérage large", strict_use = "Mesure coûteuse ou restrictive",
    confirm = "une évaluation complémentaire", second_check = "une évaluation complémentaire",
    decider = "l'intervenant ou le décideur"
  ),
  marketing = list(
    instr = "modèle", pos = "acheteurs", neg = "non-acheteurs", pos1 = "acheteur", neg1 = "non-acheteur",
    event = "l'achat", is_pos1 = "correspond réellement à un achat",
    is_pos_pl = "correspondent réellement à un achat",
    tradeoff = "du ciblage", broad_use = "Ciblage large", strict_use = "Sollicitation coûteuse",
    confirm = "une validation complémentaire", second_check = "une seconde sélection",
    decider = "le responsable de la campagne"
  ),
  education = list(
    instr = "modèle", pos = "cas de réussite", neg = "cas d'échec",
    pos1 = "cas de réussite", neg1 = "cas d'échec",
    event = "la réussite", is_pos1 = "correspond réellement à une réussite",
    is_pos_pl = "correspondent réellement à une réussite",
    tradeoff = "de la sélection", broad_use = "Signalement large", strict_use = "Ressource rare ou coûteuse",
    confirm = "une évaluation complémentaire", second_check = "une évaluation complémentaire",
    decider = "le comité ou le décideur"
  )
)
for (nm in names(vocabularies)) vocabularies[[nm]] <- c(vocabularies[[nm]], vocab_extra[[nm]])

base_seed <- 124254
n_boot <- 1000   # rééchantillonnages pour l'IC de l'AUC
n_boot_curves <- 40  # courbes affichées pour illustrer la variabilité

simulate_data <- function(scenario, n, seed) {
  set.seed(seed)
  sc <- scenarios[[scenario]]
  tibble(
    prob = c(sc$malades(n), sc$sains(n)),
    class = factor(
      rep(c("Maladie présente", "Maladie absente"), each = n),
      levels = c("Maladie présente", "Maladie absente")
    )
  )
}

# ===========================================================================
# Couleurs : la teinte code le statut réel, la nuance code le résultat du test
# (foncé = test positif, pâle = test négatif)
# ===========================================================================

case_levels <- c("Vrais positifs", "Faux négatifs", "Faux positifs", "Vrais négatifs")
case_cols <- c(
  "Vrais positifs" = "#D55E00",
  "Faux négatifs" = "#F3B48C",
  "Faux positifs" = "#0072B2",
  "Vrais négatifs" = "#9DC8E6"
)
point_col <- "#D55E00"

# ===========================================================================
# Mise en forme (convention française : virgule décimale)
# ===========================================================================

# Arrondi scolaire : une demie s'arrondit toujours vers le haut (88,5 -> 89).
# round() de R arrondit les demies au pair (88,5 -> 88), ce qui déroute les
# étudiants qui refont les calculs à la main. Le petit epsilon neutralise les
# erreurs de représentation binaire (0,885 × 100 = 88,49999…).
round_half_up <- function(x, digits = 0) {
  m <- 10^digits
  sign(x) * floor(abs(x) * m + 0.5 + 1e-7) / m
}

fmt_num <- function(x, digits = 2) {
  if (length(x) == 0 || !is.finite(x)) return("—")
  formatC(round_half_up(x, digits), format = "f", digits = digits, decimal.mark = ",")
}

pct <- function(x, digits = 1) {
  if (length(x) == 0 || !is.finite(x)) return("—")
  paste0(formatC(round_half_up(100 * x, digits), format = "f", digits = digits, decimal.mark = ","), " %")
}

# Espace insécable comme séparateur des milliers : « 1 000 » ne se coupe pas
n_people <- function(x) {
  formatC(as.integer(round_half_up(x)), format = "d", big.mark = "\u00a0")
}

# Étiquettes d'axes à virgule décimale (0,25 plutôt que 0.25)
axe_virgule <- function(b) formatC(b, format = "f", digits = 2, decimal.mark = ",")

# Effectifs entiers cohérents pour une transposition à N personnes. On arrondit
# d'abord les deux marges, puis une case par marge; l'autre est son complément.
natural_counts <- function(info, n = 1000) {
  n_sick <- round_half_up(n * info$prevalence)
  n_healthy <- n - n_sick
  tp <- round_half_up(n_sick * info$sensitivity)
  fp <- round_half_up(n_healthy * (1 - info$specificity))

  list(
    sick = n_sick,
    healthy = n_healthy,
    tp = tp,
    fn = n_sick - tp,
    fp = fp,
    tn = n_healthy - fp
  )
}

# Accord en nombre (règle française : 0 et 1 au singulier)
plural <- function(x, singular, plural_form) {
  if (round_half_up(x) <= 1) singular else plural_form
}

# Paragraphes d'interprétation : htmltools sépare les enfants d'une balise par un
# saut de ligne, que le navigateur affiche comme une espace (« 0,55 , la »).
# On assemble donc les morceaux en une seule chaîne HTML, en n'ajoutant une espace
# entre deux fragments de texte que si un mot en suit un autre.
collect_pieces <- function(x) {
  if (is.null(x)) return(list())
  if (inherits(x, "shiny.tag") || inherits(x, "html")) {
    return(list(list(text = FALSE, s = as.character(x))))
  }
  if (is.list(x)) return(do.call(c, lapply(x, collect_pieces)))
  list(list(text = TRUE, s = paste0(as.character(x), collapse = "")))
}

join_pieces <- function(pieces) {
  out <- ""
  prev_text <- FALSE
  for (pc in pieces) {
    if (pc$text && prev_text &&
        grepl("[\\p{L}\\p{N}.,;:!?»)%]$", out, perl = TRUE) &&
        grepl("^[\\p{L}\\p{N}«(]", pc$s, perl = TRUE)) {
      out <- paste0(out, " ")
    }
    out <- paste0(out, if (pc$text) htmltools::htmlEscape(pc$s) else pc$s)
    prev_text <- pc$text
  }
  out
}

flat_tag <- function(tag_fun) {
  function(...) {
    args <- list(...)
    nm <- names(args)
    if (is.null(nm)) nm <- rep("", length(args))
    do.call(tag_fun, c(args[nm != ""], list(HTML(join_pieces(collect_pieces(args[nm == ""]))))))
  }
}
P <- flat_tag(tags$p)
LI <- flat_tag(tags$li)

# Valeur qui change avec les curseurs : mise en évidence dans le texte
# (.noWS évite l'espace parasite qu'ajouterait le navigateur avant une virgule ou un point)
v <- function(x) tags$strong(class = "val", x, .noWS = "outside")

# Place l'étiquette d'un point à l'intérieur du cadre [0, 1] × [0, 1]
# `bas` : en dessous de cette hauteur, l'étiquette passe au-dessus du point
# (dans l'onglet précision-rappel, l'étiquette du rappel occupe le bas du graphique).
label_position <- function(x, y, prefer_left = FALSE, bas = 0.15) {
  if (!is.finite(x) || !is.finite(y)) return(list(x = 0.5, y = 0.5, hjust = 0.5))
  go_left <- if (prefer_left) x > 0.3 else x > 0.65
  list(
    x = if (go_left) x - 0.03 else x + 0.03,
    hjust = if (go_left) 1 else 0,
    y = if (y < bas) y + 0.08 else y - 0.08
  )
}

ppv_at <- function(p, se, sp) {
  d <- p * se + (1 - p) * (1 - sp)
  if (is.finite(d) && d > 0) p * se / d else NA_real_
}

auc_label <- function(a) {
  if (a >= 0.9) "exceptionnelle"
  else if (a >= 0.8) "excellente"
  else if (a >= 0.7) "acceptable"
  else if (a > 0.55) "faible"
  else "nulle"
}

# Le curseur avance par pas de 0,01. Les bornes 0 et 1 représentent les deux
# décisions extrêmes : tout le monde positif ou tout le monde négatif.
threshold_grid <- round(seq(0, 1, by = 0.01), 2)
# Grille fine pour tracer les courbes selon le seuil (contient la grille du curseur)
fine_grid <- round(seq(0, 1, by = 0.005), 3)

grid_stats <- function(d, thresholds = threshold_grid) {
  sick <- d$class == "Maladie présente"
  pos <- sort(d$prob[sick])
  neg <- sort(d$prob[!sick])
  # findInterval(left.open = TRUE) compte les scores strictement inférieurs au seuil
  tibble(
    .threshold = thresholds,
    sensitivity = 1 - findInterval(thresholds, pos, left.open = TRUE) / length(pos),
    specificity = findInterval(thresholds, neg, left.open = TRUE) / length(neg)
  ) %>%
    mutate(fpr = 1 - specificity, youden = sensitivity + specificity - 1)
}

# ===========================================================================
# Calculs ROC
# ===========================================================================

summarise_roc <- function(d) {
  curve <- yardstick::roc_curve(d, class, prob, event_level = "first")
  auc <- yardstick::roc_auc(d, class, prob, event_level = "first")$.estimate
  tc <- curve %>%
    filter(is.finite(.threshold)) %>%
    mutate(youden = sensitivity + specificity - 1, fpr = 1 - specificity)

  sens_at_fpr <- function(max_fpr) {
    vals <- tc$sensitivity[tc$fpr <= max_fpr + 1e-9]
    if (length(vals)) max(vals) else 0
  }

  gs <- grid_stats(d)
  sens_ok <- gs %>% filter(sensitivity >= 0.90)
  spec_ok <- gs %>% filter(specificity >= 0.90)

  list(
    curve = curve,
    auc = auc,
    tc = tc,
    grid = gs,
    youden_point = gs %>% arrange(desc(youden), .threshold) %>% slice(1),
    sens_threshold = if (nrow(sens_ok)) max(sens_ok$.threshold) else min(threshold_grid),
    spec_threshold = if (nrow(spec_ok)) min(spec_ok$.threshold) else max(threshold_grid),
    steep_sens = sens_at_fpr(0.05),
    plateau_sens = sens_at_fpr(0.25),
    fpr_full_sens = min(tc$fpr[tc$sensitivity >= 1 - 1e-9])
  )
}

# AUC par la statistique de Mann-Whitney (ex aequo comptés pour moitié)
fast_auc <- function(pos, neg) {
  n1 <- length(pos)
  n0 <- length(neg)
  r <- rank(c(pos, neg))
  (sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Courbe précision-rappel déduite de la ROC pour une prévalence p donnée
pr_points <- function(tc, p) {
  tc %>%
    transmute(
      recall = sensitivity,
      precision = (p * sensitivity) / (p * sensitivity + (1 - p) * (1 - specificity))
    ) %>%
    filter(is.finite(precision)) %>%
    arrange(recall)
}

# Prévalences des courbes « fantômes » de l'onglet précision-rappel
ghost_prevalences <- c(0.05, 0.20, 0.40)

# Points d'une courbe ROC empirique, pour les courbes bootstrap
fast_roc <- function(pos, neg) {
  scores <- c(pos, neg)
  is_pos <- rep(c(TRUE, FALSE), c(length(pos), length(neg)))
  o <- order(scores, decreasing = TRUE)
  tibble(
    fpr = c(0, cumsum(!is_pos[o]) / length(neg)),
    tpr = c(0, cumsum(is_pos[o]) / length(pos))
  )
}

# ===========================================================================
# Interface
# ===========================================================================

interp_css <- "
h3.block-title { font-size: 20px; margin-top: 8px; margin-bottom: 8px; }
.roc-title-row { display: flex; align-items: baseline; justify-content: space-between; width: 100%; }
.manual-link { font-size: 14px; font-weight: 400; color: #2c7fb8; text-decoration: none; white-space: nowrap; }
.manual-link:hover, .manual-link:focus { color: #155a8a; text-decoration: underline; }
.interp details { border-top: 1px solid #ddd; padding: 6px 2px; }
.interp details:last-child { border-bottom: 1px solid #ddd; }
.interp summary { font-weight: bold; font-size: 15px; cursor: pointer; color: #2c3e50; }
.interp summary:hover { color: #D55E00; }
.interp details > div { margin-top: 6px; }
.interp p, .interp li { font-size: 14px; line-height: 1.45; }
.interp-scroll { max-height: 560px; overflow-y: auto; padding-right: 10px; }
.val { color: #D55E00; }
.interp .formula { text-align: center; font-size: 15px; margin: 8px 0; }
.roc-map { margin: 8px 4px 10px; padding: 8px 10px; border-left: 4px solid #D55E00;
           background: #fff8f3; font-size: 14px; line-height: 1.4; }
.note { font-size: 13px; color: #555; font-style: italic; }
table.bayes { margin: 6px 0 10px; border-collapse: collapse; font-size: 14px; }
table.bayes th, table.bayes td { border: 1px solid #ccc; padding: 3px 8px; text-align: right; }
table.bayes th:first-child, table.bayes td:first-child { text-align: left; }
table.bayes .tp { background: #F9D3BA; }
table.bayes .fn { background: #FCEADF; }
table.bayes .fp { background: #BFDAEC; }
table.bayes .tn { background: #E3EFF8; }
table.decision { font-size: 13px; margin-bottom: 8px; }
.swatch { display: inline-block; width: 14px; height: 14px; border-radius: 2px;
          vertical-align: -2px; margin-right: 6px; }
.questions { font-size: 14px; line-height: 1.5; margin: 10px 0 12px; padding: 8px 12px; }
.case-study-guide { margin-top: -4px; padding: 6px 8px; border-left: 3px solid #2c7fb8;
                    background: #f5f9fc; line-height: 1.4; color: #334; }
.sample-controls { margin-top: 8px; border: 1px solid #d7d7d7; border-radius: 3px; background: #fafafa; }
.sample-controls summary { padding: 7px 9px; cursor: pointer; font-weight: 600; color: #2c3e50; list-style: none; }
.sample-controls summary::-webkit-details-marker { display: none; }
.sample-controls summary::before { content: '▶'; display: inline-block; width: 17px; color: #2c7fb8; }
.sample-controls[open] summary::before { content: '▼'; }
.sample-controls .form-group { margin: 8px 9px; }
.sample-controls .btn { margin: 0 9px 10px; }
.glossary { margin-top: 12px; }
.glossary h4 { color: #2c3e50; border-bottom: 2px solid #D55E00; padding-bottom: 3px; margin-top: 18px; }
.glossary dt { font-size: 14px; margin-top: 10px; }
.glossary dd { font-size: 14px; line-height: 1.45; margin-left: 0; }
.glossary .gl-formula { display: block; margin: 4px 0 2px 14px; font-family: Georgia, serif; font-size: 14.5px; }
.glossary .gl-alias { font-weight: normal; color: #666; }
"

section <- function(title, output_id, open = FALSE) {
  tags$details(
    open = if (open) NA else NULL,
    tags$summary(title),
    uiOutput(output_id)
  )
}

# ---------------------------------------------------------------------------
# Glossaire
# ---------------------------------------------------------------------------

term <- function(name, definition, formula = NULL, alias = NULL) {
  tagList(
    tags$dt(tags$strong(name), if (!is.null(alias)) tags$span(class = "gl-alias", paste0(" (", alias, ")"))),
    tags$dd(definition, if (!is.null(formula)) tags$span(class = "gl-formula", HTML(formula)))
  )
}

glossary_ui <- div(
  class = "glossary",
  tags$p(
    class = "note",
    HTML(paste(
      "Notations : Se = sensibilité, Sp = spécificité, p = prévalence; VP, FP, VN, FN =",
      "vrais positifs, faux positifs, vrais négatifs, faux négatifs; C<sub>FP</sub> et",
      "C<sub>FN</sub> = coûts d'un faux positif et d'un faux négatif."
    ))
  ),
  fluidRow(
    column(
      6,
      tags$h4("Le test et ses résultats"),
      tags$dl(
        term("Score", "Valeur entre 0 et 1 que le test attribue à chaque personne. Plus le score est élevé, plus la maladie est probable."),
        term("Examen de référence", "Examen qui établit le statut réel (malade ou non) et sert à juger le test.", alias = "étalon-or"),
        term("Seuil de décision", "Score à partir duquel le test est déclaré positif : positif si score ≥ seuil."),
        term("Vrai positif (VP)", "Personne malade que le test déclare positive."),
        term("Faux négatif (FN)", "Personne malade que le test déclare négative : un malade manqué."),
        term("Faux positif (FP)", "Personne non malade que le test déclare positive : une fausse alerte."),
        term("Vrai négatif (VN)", "Personne non malade que le test déclare négative."),
        term("Prévalence (p)", "Proportion de malades dans la population où le test est utilisé. Elle ne modifie ni la sensibilité, ni la spécificité, ni la courbe ROC, mais elle modifie fortement les valeurs prédictives."),
        term("Échantillon d'étude", "La simulation tire autant de malades que de non-malades (n par groupe). La sensibilité et la spécificité s'y estiment; les effectifs sont ensuite transposés à la prévalence choisie."),
        term("Fréquences naturelles", "Présentation des résultats en effectifs (« sur 1 000 personnes… ») plutôt qu'en probabilités. Elle rend le raisonnement bayésien beaucoup plus intuitif.")
      ),
      tags$h4("Mesures de performance"),
      tags$dl(
        term("Sensibilité", "Proportion des malades que le test détecte.",
             "Se = VP / (VP + FN)", alias = "rappel, taux de vrais positifs"),
        term("Spécificité", "Proportion des non-malades que le test déclare négatifs.",
             "Sp = VN / (VN + FP)"),
        term("Taux de faux positifs", "Proportion des non-malades déclarés positifs à tort. C'est l'axe horizontal de la courbe ROC.",
             "1 − Sp = FP / (FP + VN)"),
        term("Valeur prédictive positive", "Proportion des résultats positifs qui correspondent réellement à une maladie. Elle dépend de la prévalence.",
             "VPP = VP / (VP + FP) = p·Se / [p·Se + (1 − p)(1 − Sp)]", alias = "précision"),
        term("Valeur prédictive négative", "Proportion des résultats négatifs qui correspondent réellement à une absence de maladie.",
             "VPN = VN / (VN + FN)"),
        term("Indice de Youden", "Résume un seuil par la somme de ses deux taux de réussite. Il vaut 0 pour un test au hasard et 1 pour un test parfait; graphiquement, c'est la distance verticale entre le point et la diagonale de la ROC.",
             "J = Se + Sp − 1"),
        term("Théorème de Bayes", "Relie la sensibilité, la spécificité et la prévalence aux valeurs prédictives. Il explique pourquoi un très bon test produit beaucoup de faux positifs lorsque la maladie est rare.")
      )
    ),
    column(
      6,
      tags$h4("Courbes et résumés"),
      tags$dl(
        term("Courbe ROC", "Sensibilité en fonction du taux de faux positifs, pour tous les seuils possibles. Elle décrit le test lui-même et ne dépend pas de la prévalence.",
             alias = "Receiver Operating Characteristic"),
        term("Diagonale", "Courbe ROC d'un test sans pouvoir discriminant, qui classerait au hasard."),
        term("Coude", "Zone où la courbe ROC tourne, entre la montée rapide et le plateau. Le point le plus éloigné de la diagonale (maximum de l'indice de Youden) en marque le centre."),
        term("AUC", "Aire sous la courbe ROC. C'est la probabilité qu'un malade tiré au hasard obtienne un score plus élevé qu'un non-malade tiré au hasard; en cas d'égalité, celle-ci compte pour moitié. Repères de Hosmer et Lemeshow : 0,7 à 0,8 acceptable, 0,8 à 0,9 excellente, 0,9 et plus exceptionnelle.",
             alias = "aire sous la courbe"),
        term("Courbe précision-rappel", "Précision (VPP) en fonction du rappel (sensibilité), pour tous les seuils. Elle dépend de la prévalence; sa ligne de base, celle d'un test au hasard, est la prévalence elle-même."),
        term("Courbe empirique", "Courbe calculée sur un échantillon fini, d'où ses marches : chaque marche correspond à une personne qui franchit le seuil et vaut 1/n.")
      ),
      tags$h4("Choisir un seuil selon les coûts"),
      tags$dl(
        term("Coût d'une erreur", HTML("Conséquence d'un faux positif (examens inutiles, anxiété, traitement superflu) ou d'un faux négatif (maladie non traitée, transmission). Seul leur rapport C<sub>FN</sub> / C<sub>FP</sub> influence le choix du seuil.")),
        term("Ratio de coûts", "Combien de fois un faux négatif est jugé plus grave qu'un faux positif. À 5 ×, manquer un malade coûte autant que cinq fausses alertes.",
             "ratio = C<sub>FN</sub> / C<sub>FP</sub>"),
        term("Coût attendu", HTML("Coût moyen des erreurs, ici pour 1 000 personnes et exprimé en unités de C<sub>FP</sub> (une unité = le coût d'un faux positif)."),
             "1 000 × [(1 − p)(1 − Sp)·C<sub>FP</sub> + p(1 − Se)·C<sub>FN</sub>]"),
        term("Droite d'iso-coût", "Dans le plan ROC, l'ensemble des points (taux de faux positifs, sensibilité) qui entraînent le même coût attendu. Ces points sont alignés : les iso-coûts forment une famille de droites parallèles, toutes de même pente m. Plus une droite est haute, plus le coût qu'elle représente est faible.",
             "m = [(1 − p) / p] × (C<sub>FP</sub> / C<sub>FN</sub>)"),
        term("Seuil de coût minimal", "Seuil dont le point ROC minimise le coût attendu. Géométriquement, une droite d'iso-coût de pente m soutient la courbe ROC (ou, rigoureusement, son enveloppe convexe) au meilleur point. Pour le trouver, on avance le long de la courbe tant qu'elle monte plus vite que m : chaque pas ajoute des faux positifs, mais récupère assez de malades pour en valoir la peine. On s'arrête là où la courbe devient moins raide que m.",
             alias = "seuil optimal"),
        term("Croisement Se = Sp", "Seuil où la sensibilité et la spécificité sont égales. Il ne coïncide généralement pas avec le seuil de Youden : le croisement égalise les deux taux, alors que Youden maximise leur somme, ce qui se produit là où les distributions des scores des deux groupes ont la même hauteur.",
             alias = "seuil d'équilibre"),
        term("Courbe de coût", "Coût attendu tracé en fonction du seuil. Elle a généralement une forme en U, et son creux est le seuil de coût minimal. La zone presque optimale réunit les seuils dont le coût dépasse le minimum d'au plus 5 %."),
        term("Lien avec l'indice de Youden",HTML("Maximiser l'indice de Youden revient à chercher le point où une droite de pente 1 soutient la ROC (ou son enveloppe convexe). Le seuil de Youden est donc le seuil de coût minimal dans le cas particulier où p × C<sub>FN</sub> = (1 − p) × C<sub>FP</sub>. Il ignore la prévalence et les coûts réels."))
      ),
      tags$h4("Incertitude"),
      tags$dl(
        term("Intervalle de confiance à 95 %", "Plage de valeurs plausibles pour l'AUC de la population, compte tenu de la taille de l'échantillon. Sa largeur diminue environ comme 1/√n.",
             alias = "IC 95 %"),
        term("Bootstrap", "Méthode qui rééchantillonne les données avec remise, dans chaque groupe, et recalcule l'AUC un grand nombre de fois (ici 1 000). Les percentiles 2,5 et 97,5 de ces valeurs donnent l'IC."),
        term("Variabilité d'échantillonnage", "Un autre échantillon tiré de la même population donnerait une autre courbe. Les courbes bootstrap grises en montrent l'étendue."),
        term("Validation externe", "Évaluation du test sur une nouvelle population, idéalement dans un autre lieu ou à une autre période. Un intervalle de confiance quantifie l'incertitude dans l'échantillon d'étude; il ne garantit pas que le test se comportera aussi bien ailleurs.")
      )
    )
  )
)

# ---------------------------------------------------------------------------
# Mise en page : barre latérale étroite, panneau principal en grille 2 × 2
# ---------------------------------------------------------------------------

ui <-
  pageWithSidebar(
    headerPanel(
      tags$div(
        class = "roc-title-row",
        tags$span("Comprendre la courbe ROC"),
        tags$a(
          class = "manual-link",
          href = "https://dcstats.org/ROC/",
          target = "_blank",
          rel = "noopener",
          icon("book-open"),
          " Manuel d’accompagnement"
        )
      )
    ),
    sidebarPanel(
      width = 3,
      tags$p(
        "Contexte simulé : un modèle attribue à chaque personne un score entre 0 et 1.",
        "Une information de référence établit ensuite si l'événement étudié est présent."
      ),
      tags$h4("1. Choisir une activité"),
      selectInput("case_study", "Exploration libre ou étude de cas", choices = case_study_choices, selected = "libre"),
      uiOutput("case_study_guide"),
      hr(),
      conditionalPanel(
        condition = "input.case_study === 'libre'",
        tags$h4("Le modèle (exploration libre)"),
        radioButtons(
          "scenario", "Pouvoir discriminant du modèle",
          choices = scenario_choices, selected = "excellent"
        ),
        tags$details(
          class = "sample-controls",
          tags$summary("Afficher les réglages avancés de l'échantillon"),
          sliderInput(
            "n_group", "Taille de l'échantillon (par groupe)",
            min = 50, max = 2000, value = 1000, step = 50, sep = " "
          ),
          actionButton("resample", "Tirer un nouvel échantillon", icon = icon("shuffle"))
        ),
        hr()
      ),
      tags$h4("2. La décision"),
      tags$p(
        "Le seuil de décision indique à partir de quel score le modèle signale un cas positif."
      ),
      radioButtons(
        "threshold_rule",
        "Comment choisir le seuil ?",
        choices = c(
          "Choix manuel" = "manual",
          "Indice de Youden" = "youden",
          "Sensibilité ≥ 90 %" = "sensitivity",
          "Spécificité ≥ 90 %" = "specificity",
          "Coût minimal" = "cost"
        ),
        selected = "manual"
      ),
      conditionalPanel(
        condition = "input.threshold_rule === 'manual'",
        sliderInput("cut_point", "Seuil de décision", 0, 1, 0.5, step = 0.01)
      ),
      sliderInput(
        "prevalence", "Prévalence de l'événement (%)",
        min = 1, max = 50, value = 10, step = 1, ticks = FALSE
      ),
      sliderInput(
        "cost_ratio",
        "Ratio de coûts : FN / FP",
        min = 0.25, max = 20, value = 1, step = 0.25, post = " ×", ticks = FALSE
      ),
      tags$small(
        "À 1 ×, les deux erreurs coûtent autant. À 5 ×, manquer un cas positif est jugé",
        "cinq fois plus grave qu'une fausse alerte."
      ),
      hr(),
      tags$small(
        tags$strong("À retenir. "),
        "La ROC et l'AUC évaluent le modèle; la prévalence et les coûts déterminent",
        "le seuil utile et les valeurs prédictives."
      )
    ),
    mainPanel(
      width = 9,
      tags$head(
        tags$style(HTML(interp_css)),
        # Virgule décimale dans l'affichage des curseurs (0,25 × plutôt que 0.25 ×)
        # Shiny réinstalle son propre formateur à chaque mise à jour d'un curseur;
        # on enveloppe donc la méthode interne _prettify d'ionRangeSlider, commune
        # à tous les curseurs, une fois ceux-ci initialisés.
        tags$script(HTML("
          $(document).on('shiny:sessioninitialized', function() {
            var first = $('.js-range-slider').first().data('ionRangeSlider');
            if (!first) return;
            var proto = Object.getPrototypeOf(first);
            if (proto._virguleDecimale) return;
            proto._virguleDecimale = true;
            var original = proto._prettify;
            proto._prettify = function(n) {
              return String(original.call(this, n)).replace('.', ',');
            };
            $('.js-range-slider').each(function() {
              var s = $(this).data('ionRangeSlider');
              if (s) s.update({});
            });
          });
        "))
      ),

      # Rangée 1 : les scores à gauche, les conséquences du seuil à droite
      fluidRow(
        column(
          7,
          uiOutput("hist_title"),
          plotOutput("hist", height = "340px"),
          uiOutput("hist_note")
        ),
        column(
          5,
          uiOutput("decision_title"),
          uiOutput("criterion_explanation"),
          textOutput("prevalence_note"),
          uiOutput("decision_table"),
          textOutput("interpretation")
        )
      ),

      div(
        class = "well well-sm questions",
        tags$strong("Trois questions complémentaires. "),
        tags$strong("Selon le seuil : "),
        "que gagne-t-on et que perd-on en déplaçant le seuil ? ",
        tags$strong("ROC : "),
        "le modèle sépare-t-il les cas positifs des autres ? ",
        tags$strong("Précision-rappel : "),
        "parmi les résultats positifs signalés, combien correspondent réellement à l'événement étudié ?"
      ),

      # Rangée 2 : chaque courbe à gauche, son interprétation à droite
      tabsetPanel(
        tabPanel(
          "Sensibilité et spécificité",
          br(),
          fluidRow(
            column(
              6,
              plotOutput("sesp", height = "520px"),
              uiOutput("sesp_legend"),
              checkboxInput("show_pv", "Afficher les valeurs prédictives (VPP, VPN) à la prévalence choisie", TRUE)
            ),
            column(
              6,
              div(
                class = "interp interp-scroll",
                style = "max-height: 640px;",
                tags$p(class = "note",
                       "Les valeurs en orange se mettent à jour lorsque vous changez les réglages."),
                section("Lecture du graphique", "sesp_axes", open = TRUE),
                section("Le lien avec l'histogramme et la courbe ROC", "sesp_links"),
                section(textOutput("sesp_point_title", inline = TRUE), "sesp_point"),
                section("Le croisement n'est pas le seuil de Youden", "sesp_youden"),
                section("Les valeurs prédictives selon le seuil", "sesp_pv"),
                section("Le coût attendu selon le seuil", "sesp_cost")
              )
            )
          )
        ),
        tabPanel(
          "Courbe ROC",
          br(),
          fluidRow(
            column(
              6,
              plotOutput("roc", height = "420px"),
              uiOutput("roc_legend"),
              uiOutput("roc_mapping"),
              checkboxInput("show_cost", "Afficher la droite d'iso-coût et le seuil de coût minimal", TRUE),
              checkboxInput("show_boot", "Afficher la variabilité d'échantillonnage (courbes bootstrap)", FALSE)
            ),
            column(
              6,
              div(
                class = "interp interp-scroll",
                tags$p(class = "note",
                       "Les valeurs en orange se mettent à jour lorsque vous changez les réglages."),
                section("Lecture des axes et de la diagonale", "roc_axes", open = TRUE),
                section("Ce que montre cette courbe-ci", "roc_shape"),
                section("L'AUC : ce qu'elle signifie", "roc_auc"),
                section(textOutput("roc_point_title", inline = TRUE), "roc_point"),
                section("Ce que la courbe ROC ne montre pas", "roc_limits"),
                section("Choisir un seuil selon les coûts", "roc_choice")
              )
            )
          )
        ),
        tabPanel(
          "Courbe précision-rappel",
          br(),
          fluidRow(
            column(
              6,
              tags$p(
                "La précision correspond à la proportion de résultats positifs qui sont corrects.",
                "Elle dépend de la prévalence de l'événement."
              ),
              plotOutput("pr_curve", height = "380px"),
              uiOutput("pr_legend"),
              checkboxInput(
                "show_ghost",
                "Afficher le même modèle à d'autres prévalences (5 %, 20 %, 40 %)",
                FALSE
              )
            ),
            column(
              6,
              div(
                class = "interp interp-scroll",
                tags$p(class = "note",
                       "Les valeurs en orange se mettent à jour lorsque vous changez les réglages."),
                section("Lecture des axes", "pr_axes", open = TRUE),
                section("Ce que montre cette courbe-ci", "pr_shape"),
                section(textOutput("pr_point_title", inline = TRUE), "pr_point"),
                section("Pourquoi la compléter avec la courbe ROC", "pr_roc"),
                section("Conséquence pratique", "pr_practice")
              )
            )
          )
        ),
        tabPanel("Glossaire", uiOutput("glossary_context"), glossary_ui)
      )
    )
  )

# ===========================================================================
# Serveur
# ===========================================================================

server <-
  function(input, output, session) {

    # --- Données et résumés ROC --------------------------------------------

    case_seed <- reactive({
      if (input$case_study == "libre") base_seed + input$resample else base_seed
    })

    current_vocab <- reactive({
      vocabularies[[case_studies[[input$case_study]]$vocab]]
    })

    sim_data <- reactive({
      simulate_data(input$scenario, input$n_group, case_seed())
    })

    roc_info <- reactive(summarise_roc(sim_data()))

    is_sick <- reactive(sim_data()$class == "Maladie présente")

    boot_auc <- reactive({
      d <- sim_data()
      pos <- d$prob[is_sick()]
      neg <- d$prob[!is_sick()]
      set.seed(base_seed + 1)
      aucs <- replicate(n_boot, fast_auc(
        sample(pos, length(pos), replace = TRUE),
        sample(neg, length(neg), replace = TRUE)
      ))
      unname(quantile(aucs, c(0.025, 0.975)))
    })

    boot_curves <- reactive({
      d <- sim_data()
      pos <- d$prob[is_sick()]
      neg <- d$prob[!is_sick()]
      set.seed(base_seed + 2)
      bind_rows(lapply(seq_len(n_boot_curves), function(b) {
        fast_roc(
          sample(pos, length(pos), replace = TRUE),
          sample(neg, length(neg), replace = TRUE)
        ) %>% mutate(rep = b)
      }))
    })

    # Seuil qui minimise le coût attendu, en unités de « coût d'un faux positif »
    cost_per_1000 <- function(fpr, se, p, ratio) {
      1000 * ((1 - p) * fpr + p * ratio * (1 - se))
    }

    cost_opt <- reactive({
      p <- input$prevalence / 100
      roc_info()$grid %>%
        mutate(cost = cost_per_1000(fpr, sensitivity, p, input$cost_ratio)) %>%
        arrange(cost, desc(.threshold)) %>%
        slice(1)
    })

    # Pente de la droite d'iso-coût dans le plan ROC
    iso_slope <- reactive({
      p <- input$prevalence / 100
      ((1 - p) / p) / input$cost_ratio
    })

    # --- Règles de choix du seuil ------------------------------------------

    observeEvent(input$case_study, ignoreInit = TRUE, {
      cs <- case_studies[[input$case_study]]
      if (input$case_study == "libre") return()

      updateRadioButtons(session, "scenario", selected = cs$scenario)
      updateSliderInput(session, "n_group", value = 1000)
      updateSliderInput(session, "prevalence", value = cs$prevalence)
      updateSliderInput(session, "cost_ratio", value = cs$cost_ratio)
      updateRadioButtons(session, "threshold_rule", selected = cs$rule)
      if (cs$rule == "manual") updateSliderInput(session, "cut_point", value = 0.50)
    })

    output$case_study_guide <- renderUI({
      cs <- case_studies[[input$case_study]]
      if (input$case_study == "libre") {
        return(tags$small("Choisissez un cas pour appliquer ses réglages de référence et retrouver les résultats du manuel."))
      }
      tags$div(
        class = "case-study-guide",
        tags$small(
          tags$strong("Repère. "),
          "Les réglages du modèle et l'échantillon de référence sont fixés pour reproduire le manuel. ",
          "Choisissez « Exploration libre » pour les modifier. ", cs$focus
        )
      )
    })

    observe({
      rule <- input$threshold_rule
      if (rule == "manual") return()
      ri <- roc_info()
      th <- switch(
        rule,
        youden = ri$youden_point$.threshold,
        sensitivity = ri$sens_threshold,
        specificity = ri$spec_threshold,
        cost = cost_opt()$.threshold
      )
      updateSliderInput(session, "cut_point", value = th)
    })

    cut_stats <- reactive({
      d <- sim_data()
      predicted_risk <- d$prob >= input$cut_point
      observed_event <- is_sick()
      prevalence <- input$prevalence / 100
      screened_n <- 1000
      sensitivity <- mean(predicted_risk[observed_event])
      specificity <- mean(!predicted_risk[!observed_event])

      true_positive <- screened_n * prevalence * sensitivity
      false_negative <- screened_n * prevalence * (1 - sensitivity)
      false_positive <- screened_n * (1 - prevalence) * (1 - specificity)
      true_negative <- screened_n * (1 - prevalence) * specificity

      tibble(
        threshold = input$cut_point,
        prevalence = prevalence,
        sensitivity = sensitivity,
        specificity = specificity,
        true_positive = true_positive,
        false_positive = false_positive,
        true_negative = true_negative,
        false_negative = false_negative,
        ppv = true_positive / (true_positive + false_positive),
        npv = true_negative / (true_negative + false_negative)
      )
    })

    pr_curve_data <- reactive(pr_points(roc_info()$tc, input$prevalence / 100))

    # Prévalence de comparaison pour montrer l'effet de la prévalence
    alt_prev <- reactive({
      if (input$prevalence <= 25) 0.40 else 0.10
    })

    # --- Histogramme en quatre cases ---------------------------------------

    hist_data <- reactive({
      d <- sim_data()
      th <- input$cut_point
      base_breaks <- seq(0, 1, by = 0.04)
      breaks <- sort(c(base_breaks[abs(base_breaks - th) > 1e-6], th))

      d %>%
        mutate(idx = findInterval(prob, breaks, rightmost.closed = TRUE)) %>%
        count(class, idx) %>%
        mutate(
          xmin = breaks[idx],
          xmax = breaks[idx + 1],
          positive = xmin >= th - 1e-9,
          sick = class == "Maladie présente",
          case = factor(
            case_when(
              sick & positive ~ "Vrais positifs",
              sick & !positive ~ "Faux négatifs",
              !sick & positive ~ "Faux positifs",
              TRUE ~ "Vrais négatifs"
            ),
            levels = case_levels
          ),
          # hauteur ramenée à un intervalle de largeur 0,04
          height = n * 0.04 / (xmax - xmin),
          y = if_else(sick, height, -height)
        )
    })

    output$hist <- renderPlot({
      hd <- hist_data()
      th <- input$cut_point
      vc <- current_vocab()
      top <- max(hd$y, 1) * 1.15  # marge pour les étiquettes du seuil
      bottom <- min(hd$y, -1)
      # Les noms des groupes se placent du côté opposé au seuil, pour ne pas
      # chevaucher les étiquettes « positif / négatif » écrites de part et d'autre.
      group_right <- th < 0.5
      group_x <- if (group_right) 0.995 else 0.005
      group_hjust <- if (group_right) 1 else 0
      long_labels <- max(nchar(vc$case_labels)) > 16

      ggplot(hd) +
        geom_rect(
          aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = y, fill = case),
          colour = "white", linewidth = 0.2
        ) +
        geom_hline(yintercept = 0, colour = "grey30") +
        geom_vline(xintercept = th, linewidth = 1, colour = "black") +
        annotate("text", x = group_x, y = top, label = vc$group_positive,
                 hjust = group_hjust, vjust = 1, size = 4.5, fontface = "bold", colour = "#A04000") +
        annotate("text", x = group_x, y = bottom, label = vc$group_negative,
                 hjust = group_hjust, vjust = 0, size = 4.5, fontface = "bold", colour = "#00507F") +
        annotate("text", x = th, y = top, label = paste0(vc$action_negative, "  "),
                 hjust = 1, vjust = 1, size = 3.8) +
        annotate("text", x = th, y = top, label = paste0("  ", vc$action_positive),
                 hjust = 0, vjust = 1, size = 3.8) +
        scale_fill_manual(values = case_cols, breaks = case_levels, labels = vc$case_labels, drop = FALSE, name = NULL) +
        scale_y_continuous(labels = function(b) n_people(abs(b))) +
        scale_x_continuous(limits = c(0, 1), labels = axe_virgule, expand = expansion(mult = 0.01)) +
        labs(x = vc$score_axis, y = "Nombre de personnes") +
        guides(fill = guide_legend(nrow = if (long_labels) 2 else 1, byrow = TRUE)) +
        theme(
          legend.position = "top",
          legend.text = element_text(size = 13),
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13),
          plot.margin = margin(5.5, 16, 5.5, 5.5)  # place pour l'étiquette « 1,00 »
        )
    })

    output$hist_note <- renderUI({
      vc <- current_vocab()
      P(
        class = "note",
        vc$group_positive, " au-dessus de l'axe, ", vc$group_negative, " en dessous.",
        " La teinte indique l'issue réelle; la nuance foncée indique « ", vc$action_positive,
        " ». L'histogramme montre l'échantillon d'étude (", n_people(input$n_group), " ",
        vc$sample_positive, " et ", n_people(input$n_group), " ", vc$sample_negative,
        "); le tableau de droite transpose",
        "les résultats à 1 000 personnes selon la prévalence choisie."
      )
    })

    # --- Tableau de décision -----------------------------------------------

    output$hist_title <- renderUI({
      tags$h3(class = "block-title", current_vocab()$score_title)
    })

    output$decision_title <- renderUI({
      tags$h3(class = "block-title", current_vocab()$decision_title)
    })

    output$decision_table <- renderUI({
      info <- cut_stats()
      nc <- natural_counts(info)
      vc <- current_vocab()
      rows <- list(
        list(vc$action_positive, vc$actual_positive, "Vrais positifs", nc$tp),
        list(vc$action_positive, vc$actual_negative, "Faux positifs", nc$fp),
        list(vc$action_negative, vc$actual_positive, "Faux négatifs", nc$fn),
        list(vc$action_negative, vc$actual_negative, "Vrais négatifs", nc$tn)
      )
      tags$table(
        class = "table table-bordered table-condensed decision",
        tags$thead(tags$tr(
          tags$th(vc$decision_column), tags$th(vc$actual_column),
          tags$th("Case"), tags$th(style = "text-align:right;", "Effectif attendu")
        )),
        tags$tbody(lapply(rows, function(r) {
          tags$tr(
            tags$td(r[[1]]), tags$td(r[[2]]),
            tags$td(tags$span(class = "swatch", style = paste0("background:", case_cols[[r[[3]]]], ";")), vc$case_labels[[r[[3]]]]),
            tags$td(style = "text-align:right;", n_people(r[[4]]))
          )
        }))
      )
    })

    output$prevalence_note <- renderText({
      vc <- current_vocab()
      paste0(
        "Effectifs attendus pour 1 000 personnes, avec une prévalence de l'événement (« ",
        vc$outcome, " ») de ",
        input$prevalence, " %."
      )
    })

    output$criterion_explanation <- renderUI({
      explanation <- switch(
        input$threshold_rule,
        manual = "Vous fixez le seuil selon le contexte de décision.",
        youden = "L'indice de Youden maximise la somme de la sensibilité et de la spécificité.",
        sensitivity = "Le seuil le plus élevé qui conserve au moins 90 % de sensibilité est retenu.",
        specificity = "Le seuil le plus bas qui conserve au moins 90 % de spécificité est retenu.",
        cost = paste0("Le seuil retenu minimise le coût attendu, compte tenu de la prévalence (",
                      input$prevalence, " %) et du ratio de coûts (",
                      fmt_num(input$cost_ratio), " ×).")
      )
      P(tags$strong("Critère : "), explanation)
    })

    output$interpretation <- renderText({
      info <- cut_stats()
      paste0(
        "Au seuil de ", fmt_num(info$threshold),
        ", la sensibilité est de ", pct(info$sensitivity),
        " et la spécificité de ", pct(info$specificity),
        ". La valeur prédictive positive est de ", pct(info$ppv),
        " et la valeur prédictive négative de ", pct(info$npv), "."
      )
    })

    # --- Sensibilité et spécificité selon le seuil -------------------------

    sesp_cols <- c(
      "Sensibilité" = "#D55E00", "Spécificité" = "#0072B2",
      "VPP" = "#CC79A7", "VPN" = "#009E73"
    )

    curve_by_threshold <- reactive({
      p <- input$prevalence / 100
      grid_stats(sim_data(), fine_grid) %>%
        mutate(
          ppv = ifelse(sensitivity > 0, p * sensitivity / (p * sensitivity + (1 - p) * fpr), NA_real_),
          npv = ifelse(specificity > 0,
                       (1 - p) * specificity / ((1 - p) * specificity + p * (1 - sensitivity)),
                       NA_real_),
          cost = cost_per_1000(fpr, sensitivity, p, input$cost_ratio)
        )
    })

    # Seuil (atteignable au curseur) où sensibilité et spécificité se croisent
    crossing_point <- reactive({
      roc_info()$grid %>%
        mutate(gap = abs(sensitivity - specificity)) %>%
        arrange(gap, .threshold) %>%
        slice(1)
    })

    # Courbe de coût sur la grille du curseur (pas de 0,01) : son creux est
    # exactement le losange du seuil de coût minimal, qui doit rester atteignable.
    cost_curve <- reactive({
      curve_by_threshold() %>% filter(.threshold %in% threshold_grid)
    })

    # Zone des seuils dont le coût dépasse le minimum d'au plus 5 %
    near_opt_zone <- reactive({
      cc <- cost_curve()
      ok <- cc$.threshold[cc$cost <= cost_opt()$cost * 1.05 + 1e-9]
      c(min(ok), max(ok))
    })

    output$sesp <- renderPlot({
      cb <- curve_by_threshold()
      info <- cut_stats()
      yp <- roc_info()$youden_point
      cr <- crossing_point()
      co <- cost_opt()
      zone <- near_opt_zone()
      th <- input$cut_point
      pv_suffix <- paste0(" (p = ", input$prevalence, " %)")

      series_names <- c("Sensibilité", "Spécificité")
      series <- bind_rows(
        tibble(t = cb$.threshold, value = cb$sensitivity, serie = "Sensibilité"),
        tibble(t = cb$.threshold, value = cb$specificity, serie = "Spécificité")
      )
      if (isTRUE(input$show_pv)) {
        series_names <- c(series_names, "VPP", "VPN")
        series <- bind_rows(
          series,
          tibble(t = cb$.threshold, value = cb$ppv, serie = "VPP"),
          tibble(t = cb$.threshold, value = cb$npv, serie = "VPN")
        )
      }
      series <- series %>%
        filter(is.finite(value)) %>%
        mutate(serie = factor(serie, levels = series_names))
      legend_labels <- c(
        "Sensibilité" = "Sensibilité", "Spécificité" = "Spécificité",
        "VPP" = paste0("VPP", pv_suffix), "VPN" = paste0("VPN", pv_suffix)
      )[series_names]

      # Étiquettes des valeurs au seuil choisi, du côté où il y a de la place
      go_left <- th > 0.8
      value_labels <- tibble(
        y = c(info$sensitivity, info$specificity),
        label = c(pct(info$sensitivity), pct(info$specificity)),
        colour = c(sesp_cols[["Sensibilité"]], sesp_cols[["Spécificité"]])
      ) %>% arrange(y)
      if (abs(value_labels$y[2] - value_labels$y[1]) < 0.07) {
        mid <- mean(value_labels$y)
        value_labels$y <- c(mid - 0.035, mid + 0.035)
      }

      common_x <- scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                                     labels = function(b) formatC(b, format = "f", digits = 2, decimal.mark = ","),
                                     expand = expansion(mult = 0.01))
      common_theme <- theme(
        axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        plot.margin = margin(5.5, 16, 5.5, 5.5)  # place pour l'étiquette « 1,00 »
      )

      p1 <- ggplot(series, aes(x = t, y = value, colour = serie, linetype = serie, linewidth = serie)) +
        geom_vline(xintercept = yp$.threshold, linetype = "dotted", colour = "grey35", linewidth = 0.8) +
        geom_vline(xintercept = co$.threshold, linetype = "longdash", colour = "grey20", linewidth = 0.6) +
        geom_vline(xintercept = th, colour = "black", linewidth = 0.9) +
        geom_step(direction = "hv") +
        geom_point(data = cr, aes(x = .threshold, y = (sensitivity + specificity) / 2),
                   inherit.aes = FALSE, shape = 21, size = 3.5, fill = "white", colour = "grey25", stroke = 1) +
        geom_point(data = tibble(x = th, y = c(info$sensitivity, info$specificity)),
                   aes(x = x, y = y), inherit.aes = FALSE,
                   colour = c(sesp_cols[["Sensibilité"]], sesp_cols[["Spécificité"]]), size = 3) +
        annotate("label", x = if (go_left) th - 0.015 else th + 0.015, y = value_labels$y,
                 label = value_labels$label, hjust = if (go_left) 1 else 0,
                 colour = value_labels$colour, fill = "white", label.size = 0, size = 4,
                 fontface = "bold") +
        scale_colour_manual(values = sesp_cols, labels = legend_labels, name = NULL) +
        scale_linetype_manual(values = c("Sensibilité" = "solid", "Spécificité" = "solid",
                                         "VPP" = "42", "VPN" = "42"),
                              labels = legend_labels, name = NULL) +
        scale_linewidth_manual(values = c("Sensibilité" = 1.3, "Spécificité" = 1.3,
                                          "VPP" = 0.8, "VPN" = 0.8),
                               labels = legend_labels, name = NULL) +
        scale_y_continuous(limits = c(0, 1), labels = function(b) paste0(round_half_up(100 * b), " %")) +
        common_x +
        labs(x = NULL, y = "Proportion") +
        guides(
          colour = guide_legend(nrow = 2, byrow = TRUE),
          linetype = guide_legend(nrow = 2, byrow = TRUE),
          linewidth = guide_legend(nrow = 2, byrow = TRUE)
        ) +
        theme(
          legend.position = "top",
          legend.text = element_text(size = 12),
          legend.key.width = grid::unit(26, "pt")
        ) +
        common_theme

      cost_now <- cost_per_1000(1 - info$specificity, info$sensitivity, info$prevalence, input$cost_ratio)
      p2 <- ggplot(cost_curve(), aes(x = .threshold, y = cost)) +
        annotate("rect", xmin = zone[1], xmax = zone[2], ymin = -Inf, ymax = Inf,
                 fill = "grey88") +
        geom_vline(xintercept = co$.threshold, linetype = "longdash", colour = "grey20", linewidth = 0.6) +
        geom_vline(xintercept = th, colour = "black", linewidth = 0.9) +
        geom_step(direction = "hv", colour = "grey20", linewidth = 0.9) +
        geom_point(data = co, aes(x = .threshold, y = cost),
                   shape = 23, size = 3.5, fill = "black", colour = "white") +
        annotate("point", x = th, y = cost_now, colour = point_col, size = 3) +
        scale_y_continuous(limits = c(0, NA), labels = function(b) n_people(b)) +
        common_x +
        labs(x = "Seuil de décision", y = "Coût attendu\n(pour 1 000)") +
        common_theme

      g1 <- ggplotGrob(p1)
      g2 <- ggplotGrob(p2)
      g <- rbind(g1, g2, size = "max")
      panel_rows <- unique(g$layout$t[grepl("^panel", g$layout$name)])
      g$heights[panel_rows] <- grid::unit(c(2.3, 1), "null")
      grid::grid.newpage()
      grid::grid.draw(g)
    })

    output$sesp_legend <- renderUI({
      yp <- roc_info()$youden_point
      cr <- crossing_point()
      co <- cost_opt()
      P(
        class = "note", style = "font-style: normal; text-align: center;",
        paste0("— seuil choisi (", fmt_num(input$cut_point), ") · ",
               "··· Youden (", fmt_num(yp$.threshold), ") · ",
               "– – coût minimal (", fmt_num(co$.threshold), ") · ",
               "○ croisement Se = Sp (", fmt_num(cr$.threshold), ") · ",
               "zone grisée : coût à moins de 5 % du minimum")
      )
    })

    output$sesp_axes <- renderUI({
      vc <- current_vocab()
      tagList(
        tags$ul(
          LI(tags$strong("Axe horizontal : "), "le seuil de décision, de 0 à 1."),
          LI(tags$strong("Sensibilité (orange) : "),
                  "proportion des", vc$pos, "dont le score atteint le seuil. Elle diminue quand le seuil monte."),
          LI(tags$strong("Spécificité (bleu) : "),
                  "proportion des", vc$neg, "dont le score reste sous le seuil. Elle augmente quand le seuil monte.")
        ),
        P(
          "Déplacer le seuil vers la droite échange de la sensibilité contre de la spécificité :",
          "c'est tout le compromis", vc$tradeoff, ", lu directement sur l'axe des seuils."
        ),
        P(
          "Les courbes en tirets (rose et vert) donnent les valeurs prédictives à la prévalence",
          "choisie. Le panneau du bas trace le coût attendu des erreurs pour 1 000 personnes."
        )
      )
    })

    output$sesp_links <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      tagList(
        P(
          tags$strong("Avec l'histogramme. "),
          "Au seuil ", v(fmt_num(info$threshold)), ", la sensibilité (", v(pct(info$sensitivity)),
          ") est la part des ", vc$pos, " situés à droite du seuil : les barres orange foncé de",
          " l'histogramme. La spécificité (", v(pct(info$specificity)), ") est la part des ",
          vc$neg, " situés à gauche : les barres bleu pâle. Les deux courbes sont donc les",
          " distributions cumulées des scores. Là où la sensibilité chute vite, beaucoup de ",
          vc$pos, " ont des scores dans cette zone."
        ),
        P(
          tags$strong("Avec la courbe ROC. "),
          "La courbe ROC trace la sensibilité contre 1 − spécificité, en effaçant l'axe des",
          " seuils. Chaque position verticale ici devient un point de la ROC : le seuil ",
          v(fmt_num(info$threshold)), " donne le point (", v(fmt_num(1 - info$specificity)), " ; ",
          v(fmt_num(info$sensitivity)), ") marqué en orange dans l'onglet « Courbe ROC ». Ce",
          " graphique-ci montre ce que la ROC cache : à quel seuil se trouve chaque point."
        )
      )
    })

    output$sesp_point_title <- renderText({
      paste0("Le seuil actuel (", fmt_num(input$cut_point), ")")
    })

    output$sesp_point <- renderUI({
      info <- cut_stats()
      gs <- roc_info()$grid
      cr <- crossing_point()
      th <- info$threshold

      step_text <- if (th <= 0.94) {
        nx <- gs[which.min(abs(gs$.threshold - (th + 0.05))), ]
        tagList(
          " En montant le seuil à ", fmt_num(nx$.threshold), ", la sensibilité passerait à ",
          v(pct(nx$sensitivity)), " (", sub("^-", "−", fmt_num(100 * (nx$sensitivity - info$sensitivity), 1)),
          " points) et la spécificité à ", v(pct(nx$specificity)), " (+",
          fmt_num(100 * (nx$specificity - info$specificity), 1), " points)."
        )
      } else {
        NULL
      }

      side_text <- if (abs(th - cr$.threshold) < 0.005) {
        "Ce seuil se trouve au croisement : sensibilité et spécificité sont à peu près égales."
      } else if (th < cr$.threshold) {
        "Ce seuil est à gauche du croisement : la sensibilité y dépasse la spécificité, on privilégie la détection."
      } else {
        "Ce seuil est à droite du croisement : la spécificité y dépasse la sensibilité, on privilégie l'évitement des fausses alertes."
      }

      tagList(
        P(
          "Au seuil ", v(fmt_num(th)), ", la sensibilité est de ", v(pct(info$sensitivity)),
          " et la spécificité de ", v(pct(info$specificity)), ".", step_text
        ),
        P(side_text)
      )
    })

    output$sesp_youden <- renderUI({
      vc <- current_vocab()
      yp <- roc_info()$youden_point
      cr <- crossing_point()
      close <- abs(yp$.threshold - cr$.threshold) <= 0.03

      tagList(
        P(
          "Les deux courbes se croisent au seuil ", v(fmt_num(cr$.threshold)),
          ", où sensibilité et spécificité valent environ ",
          v(pct((cr$sensitivity + cr$specificity) / 2, 0)), ". Le seuil de Youden, lui, est ",
          v(fmt_num(yp$.threshold)), " (J = ", fmt_num(yp$youden, 3), ").",
          if (yp$youden < 0.10) {
            paste0(" Avec un ", vc$instr, " sans pouvoir discriminant, l'indice de Youden reste proche de 0 partout : son maximum n'a guère de sens.")
          } else if (close) {
            " Ici, les deux seuils sont presque confondus, mais ce n'est pas le cas en général : essayez un autre scénario."
          } else {
            " Les deux seuils diffèrent nettement."
          }
        ),
        P(
          "Le croisement est le seuil où les deux taux sont égaux. Le seuil de Youden maximise",
          "leur somme. Ce maximum est atteint là où la sensibilité perd exactement ce que gagne",
          "la spécificité, c'est-à-dire là où les deux courbes ont des pentes opposées de même",
          "raideur, pas là où elles se croisent."
        ),
        P(
          tags$strong("Le lien avec l'histogramme. "),
          "La pente de chaque courbe est la densité des scores du groupe correspondant. Le seuil",
          " de Youden tombe donc à l'endroit où les histogrammes des ", vc$pos, " et des ", vc$neg,
          " ont la même hauteur (les deux groupes ont ici la même taille). Vérifiez sur",
          " l'histogramme du haut : vers ", v(fmt_num(yp$.threshold)), ", les barres au-dessus",
          " et au-dessous de l'axe ont des hauteurs semblables."
        )
      )
    })

    output$sesp_pv <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      cb <- curve_by_threshold()
      reachable <- cb %>% filter(.threshold %in% threshold_grid, is.finite(ppv), ppv >= 0.5)

      half_text <- if (nrow(reachable)) {
        tagList("Pour qu'un résultat positif désigne plus souvent un ", vc$pos1, " qu'un ", vc$neg1,
                " (VPP ≥ 50 %), il faut un seuil d'au moins ", v(fmt_num(min(reachable$.threshold))), ".")
      } else {
        paste0("À cette prévalence, aucun seuil ne permet qu'un résultat positif désigne plus souvent un ",
               vc$pos1, " qu'un ", vc$neg1, " (VPP ≥ 50 %).")
      }

      tagList(
        P(
          "À la prévalence de ", v(pct(info$prevalence, 0)), " et au seuil ",
          v(fmt_num(info$threshold)), ", la VPP vaut ", v(pct(info$ppv)), " et la VPN ",
          v(pct(info$npv)), "."
        ),
        P(
          "Quand le seuil monte, la VPP augmente en général : les positifs restants sont des",
          "cas de plus en plus nets. La VPN diminue, car davantage de", vc$pos, "se retrouvent",
          "parmi les négatifs. ", half_text
        ),
        P(
          "Déplacez le curseur de prévalence : la sensibilité et la spécificité ne bougent pas,",
          "mais les deux courbes de valeurs prédictives se déplacent. Vers la droite, la VPP",
          "devient irrégulière : il ne reste que quelques positifs, et chacun pèse lourd."
        )
      )
    })

    output$sesp_cost <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      p <- info$prevalence
      ratio <- input$cost_ratio
      co <- cost_opt()
      zone <- near_opt_zone()
      cost_now <- cost_per_1000(1 - info$specificity, info$sensitivity, p, ratio)
      all_pos <- 1000 * (1 - p)
      none_pos <- 1000 * p * ratio

      no_test_cost <- min(all_pos, none_pos)
      min_text <- if (co$cost >= 0.97 * no_test_cost) {
        tagList(" Entre les deux, la courbe ne descend guère sous la meilleure des deux",
                " extrémités (", v(n_people(no_test_cost)), " unités) : aucun seuil ne fait",
                " vraiment mieux que de déclarer tout le monde ",
                if (none_pos <= all_pos) "négatif" else "positif",
                ". Le ", vc$instr, " n'apporte presque rien à la décision.")
      } else if (co$.threshold >= 0.95) {
        tagList(" Le creux se trouve tout à droite : avec ces coûts et cette prévalence, le",
                " mieux est de ne déclarer presque personne positif. Le ", vc$instr, " n'apporte presque rien",
                " à la décision.")
      } else if (co$.threshold <= 0.05) {
        tagList(" Le creux se trouve tout à gauche : avec ces coûts et cette prévalence, le",
                " mieux est de déclarer presque tout le monde positif.")
      } else {
        tagList(" Entre ces deux extrêmes, la courbe dessine un creux, au seuil ",
                v(fmt_num(co$.threshold)), " (losange), pour un coût de ",
                v(fmt_num(co$cost, 0)), " unités.")
      }

      zone_text <- if (zone[2] - zone[1] < 0.03) {
        tagList("La zone presque optimale (grisée, coût à moins de 5 % du minimum) est étroite :",
                " ici, le choix précis du seuil compte.")
      } else {
        tagList("Tout seuil entre ", v(fmt_num(zone[1])), " et ", v(fmt_num(zone[2])),
                " coûte au plus 5 % de plus que le minimum (zone grisée). Dans cette zone, le",
                " choix précis importe peu, et d'autres considérations peuvent trancher.")
      }

      tagList(
        P(
          "Le panneau du bas trace le coût attendu des erreurs pour 1 000 personnes, avec une",
          " prévalence de ", v(pct(p, 0)), " et ",
          if (ratio > 1) {
            tagList("un faux négatif jugé ", v(fmt_num(ratio)), " fois plus coûteux qu'un faux positif")
          } else if (ratio < 1) {
            tagList("un faux positif jugé ", v(fmt_num(1 / ratio)), " fois plus coûteux qu'un faux négatif")
          } else {
            "deux erreurs de même coût"
          },
          " (une unité = le coût d'un faux positif)."
        ),
        P(
          "Aux extrémités, la courbe est facile à lire. Au seuil 0, tout le monde est",
          " positif : les ", n_people(all_pos), " ", vc$neg, " deviennent des faux positifs, soit ",
          v(n_people(all_pos)), " unités. Au seuil 1, personne n'est positif : les ",
          n_people(1000 * p), " ", vc$pos, " sont manqués, soit ", v(n_people(none_pos)), " unités.",
          min_text
        ),
        P(
          "Au seuil actuel, le coût vaut ", v(fmt_num(cost_now, 0)), " unités",
          if (co$cost > 0) paste0(", soit ", fmt_num(100 * (cost_now / co$cost - 1), 0),
                                  " % de plus que le minimum.") else ".",
          " ", zone_text
        ),
        P(
          tags$strong("Le lien avec la ROC. "),
          "Le minimum de cette courbe et le point d'appui de la droite d'iso-coût, dans l'onglet « Courbe",
          " ROC », désignent le même seuil. Ce sont deux façons de voir la même chose : ici",
          " comme le bas d'une courbe, là comme le point le plus haut atteint par une famille",
          " de droites parallèles."
        )
      )
    })

    # --- Courbe ROC ---------------------------------------------------------

    output$roc <- renderPlot({
      ri <- roc_info()
      info <- cut_stats()
      ci <- boot_auc()

      g <- autoplot(ri$curve) +
        scale_x_continuous(labels = axe_virgule) +
        scale_y_continuous(labels = axe_virgule) +
        labs(
          x = "1 − spécificité (taux de faux positifs)",
          y = "Sensibilité (taux de vrais positifs)"
        ) +
        theme(
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13)
        )

      if (isTRUE(input$show_boot)) {
        boot_layer <- geom_path(
          data = boot_curves(), aes(x = fpr, y = tpr, group = rep),
          inherit.aes = FALSE, colour = "grey55", alpha = 0.25, linewidth = 0.4
        )
        g$layers <- c(list(boot_layer), g$layers)
      }

      if (isTRUE(input$show_cost)) {
        co <- cost_opt()
        m <- iso_slope()
        g <- g +
          geom_abline(intercept = co$sensitivity - m * co$fpr, slope = m,
                      linetype = "longdash", colour = "grey25", linewidth = 0.6) +
          geom_point(data = co, aes(x = fpr, y = sensitivity),
                     inherit.aes = FALSE, shape = 23, size = 4, fill = "black", colour = "white")
      }

      pt <- label_position(1 - info$specificity, info$sensitivity)
      fpr_now <- 1 - info$specificity

      g +
        geom_segment(
          data = info,
          aes(x = fpr_now, xend = fpr_now, y = 0, yend = sensitivity),
          inherit.aes = FALSE, linetype = "dotted", linewidth = 0.55,
          colour = point_col, alpha = 0.75
        ) +
        geom_segment(
          data = info,
          aes(x = 0, xend = fpr_now, y = sensitivity, yend = sensitivity),
          inherit.aes = FALSE, linetype = "dotted", linewidth = 0.55,
          colour = point_col, alpha = 0.75
        ) +
        geom_point(
          data = info,
          aes(x = 1 - specificity, y = sensitivity),
          inherit.aes = FALSE, size = 4, colour = point_col
        ) +
        annotate(
          "label", x = pt$x, y = pt$y, hjust = pt$hjust,
          label = paste0("Seuil = ", fmt_num(info$threshold)),
          size = 4.5, colour = point_col, fill = "white", label.size = 0.25
        ) +
        annotate(
          "label", x = fpr_now, y = 0.015, vjust = 0,
          label = paste0("FP\n", pct(fpr_now)),
          size = 3.5, colour = point_col, fill = "white", label.size = 0.2
        ) +
        annotate(
          # Quand le point est près de l'axe vertical, l'étiquette posée sur la
          # projection le cacherait : on la décale au-dessus (ou au-dessous près
          # du sommet), dans la zone vide à gauche de la courbe.
          "label", x = 0.015,
          y = if (fpr_now >= 0.3) info$sensitivity
              else if (info$sensitivity <= 0.92) info$sensitivity + 0.07
              else info$sensitivity - 0.09,
          label = paste0("Se\n", pct(info$sensitivity)),
          hjust = 0, size = 3.5, colour = point_col, fill = "white", label.size = 0.2
        ) +
        annotate(
          "label", x = 0.98, y = 0.04,
          label = paste0("AUC = ", fmt_num(ri$auc, 3),
                         "\nIC 95 % [", fmt_num(ci[1], 3), " ; ", fmt_num(ci[2], 3), "]"),
          hjust = 1, vjust = 0, size = 4.5, fontface = "bold",
          fill = "white", label.size = 0.3
        ) +
        ggtitle(paste0("Performance du ", current_vocab()$instr, " pour tous les seuils possibles"))
    })

    output$roc_legend <- renderUI({
      items <- list(
        tags$span(tags$span(style = paste0("color:", point_col, "; font-size:16px;"), "●"),
                  paste0(" seuil choisi (", fmt_num(input$cut_point), ")"))
      )
      if (isTRUE(input$show_cost)) {
        co <- cost_opt()
        items <- c(items, list(
          " · ",
          tags$span(tags$span(style = "font-size:15px;", "◆"),
                    paste0(" seuil de coût minimal (", fmt_num(co$.threshold), ")")),
          " · ",
          tags$span(paste0("– – droite d'iso-coût, pente ", fmt_num(iso_slope(), 2)))
        ))
      }
      if (isTRUE(input$show_boot)) {
        items <- c(items, list(" · ", tags$span(style = "color:#777;",
                                                 paste0(n_boot_curves, " échantillons bootstrap"))))
      }
      P(class = "note", style = "font-style: normal; text-align: center;", items)
    })

    output$roc_mapping <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      fpr <- 1 - info$specificity
      div(
        class = "roc-map",
        tags$strong("Le seuil choisit un point sur la ROC. "),
        "Seuil ", v(fmt_num(info$threshold)), " → ",
        tags$strong("(1 − spécificité = ", pct(fpr), "; sensibilité = ", pct(info$sensitivity), ")."),
        tags$br(),
        tags$span(
          class = "note",
          paste0("Abaisser le seuil déplace le point vers le haut et vers la droite : on détecte davantage de ",
                 vc$pos, ", mais on produit aussi davantage de faux positifs.")
        )
      )
    })

    # --- Interprétation de la courbe ROC -----------------------------------

    output$roc_axes <- renderUI({
      vc <- current_vocab()
      tagList(
        tags$ul(
          LI(tags$strong("Axe vertical, sensibilité (taux de vrais positifs) : "),
                  "parmi les vrais", vc$pos, ", la proportion que le", vc$instr, "détecte."),
          LI(tags$strong("Axe horizontal, 1 − spécificité (taux de faux positifs) : "),
                  "parmi les", vc$neg, ", la proportion déclarée positive à tort.")
        ),
        P(
          "Chaque point correspond à un seuil. Seuil maximal : personne n'est déclaré",
          "positif, on est au coin (0, 0). Seuil minimal : tout le monde l'est, on est",
          "au coin (1, 1). Entre les deux, abaisser le seuil fait monter les deux taux à la fois."
        ),
        P(
          tags$strong("La correspondance à retenir : "),
          "un seuil t choisit le point (1 − spécificité au seuil t, sensibilité au seuil t).",
          " Le seuil n'est donc pas un axe du graphique : il détermine les deux coordonnées du point."
        ),
        P(
          "La diagonale pointillée représente un", vc$instr, "sans pouvoir discriminant, qui",
          "classerait au hasard. Le coin supérieur gauche (0, 1) représente le", vc$instr, "parfait :",
          "tous les", vc$pos, "détectés, aucune fausse alarme. Plus la courbe s'approche de",
          "ce coin, meilleur est le", paste0(vc$instr, ".")
        ),
        P(
          "Les projections orange du point choisi ramènent ses coordonnées sur les axes :",
          "le taux de faux positifs en bas et la sensibilité à gauche."
        )
      )
    })

    output$roc_shape <- renderUI({
      vc <- current_vocab()
      ri <- roc_info()
      yp <- ri$youden_point
      n <- input$n_group

      steep_comment <- if (ri$steep_sens >= 0.5) {
        paste0("Une grande partie des ", vc$pos, " obtient des scores que presque aucun ", vc$neg1, " n'atteint.")
      } else {
        paste0("Peu de ", vc$pos, " se distinguent nettement : les scores élevés ne leur sont pas réservés.")
      }

      elbow_text <- if (yp$youden < 0.10) {
        tagList("La courbe reste collée à la diagonale : il n'y a pas de véritable coude.",
                " Le point le plus éloigné de la diagonale (seuil ", v(fmt_num(yp$.threshold)),
                ") ne s'en écarte que de ", v(fmt_num(yp$youden, 3)), " en sensibilité.")
      } else {
        tagList("Le point le plus éloigné de la diagonale correspond au seuil ",
                v(fmt_num(yp$.threshold)), " : sensibilité de ", v(pct(yp$sensitivity, 0)),
                " pour ", v(pct(yp$fpr, 0)), " de faux positifs. C'est autour de cette zone",
                " que se trouvent en général les seuils intéressants.")
      }

      tagList(
        P(
          tags$strong("La montée initiale. "),
          "Tant que le taux de faux positifs reste sous 5 %, la sensibilité atteint ",
          v(pct(ri$steep_sens, 0)), ". ", steep_comment
        ),
        P(tags$strong("Le coude. "), elbow_text),
        P(
          tags$strong("Le plateau. "),
          "Avec 25 % de faux positifs, la sensibilité atteint ",
          v(pct(ri$plateau_sens, 0)), "; elle n'arrive à 100 % qu'avec ",
          v(pct(ri$fpr_full_sens, 0)), " de faux positifs. ",
          if (yp$youden < 0.10) {
            paste0("Ici, chaque gain de sensibilité s'achète par un gain égal de faux positifs : le ", vc$instr, " n'apporte rien.")
          } else {
            paste0("Au-delà du coude, abaisser le seuil ajoute beaucoup de fausses alarmes pour peu de ", vc$pos, " supplémentaires.")
          }
        ),
        P(
          tags$strong("Les marches d'escalier. "),
          "Elles viennent du caractère empirique de la courbe, calculée sur un échantillon",
          " fini. Une marche verticale correspond à un ", vc$pos1, " qui franchit le seuil, une marche",
          " horizontale à un ", vc$neg1, ". Avec ", v(n_people(n)), " personnes par groupe,",
          " chaque marche vaut 1/", n_people(n), ", soit ", v(fmt_num(100 / n, 2)),
          if (100 / n >= 2) " points" else " point", " de pourcentage.",
          " Réduisez la taille de l'échantillon pour voir les marches grossir."
        )
      )
    })

    output$roc_auc <- renderUI({
      vc <- current_vocab()
      ri <- roc_info()
      ci <- boot_auc()
      n <- input$n_group

      ci_comment <- if (ci[1] <= 0.5) {
        tagList(" L'intervalle contient 0,5 : on ne peut pas exclure que le ", vc$instr, " ne",
                " discrimine pas mieux que le hasard.")
      } else {
        tagList(" L'intervalle exclut 0,5 : le pouvoir discriminant ne s'explique pas par le",
                " seul hasard de l'échantillonnage.")
      }

      tagList(
        P(
          "L'aire sous la courbe vaut ", v(fmt_num(ri$auc, 3)), ". On la lit comme une",
          " probabilité : si l'on tire au hasard un ", vc$pos1, " et un ", vc$neg1, ", le ",
          vc$instr, " attribue un score plus élevé au premier dans ", v(pct(ri$auc)),
          " des cas (les éventuelles égalités comptent pour moitié)."
        ),
        P(
          "L'AUC résume la courbe entière en un seul nombre, indépendamment de tout",
          " seuil et de la prévalence. Elle vaut 0,5 pour la diagonale (le hasard) et 1",
          " pour un ", vc$instr, " parfait. Selon les repères usuels de Hosmer et Lemeshow",
          " (0,7 à 0,8 : acceptable; 0,8 à 0,9 : excellente; 0,9 et plus : exceptionnelle),",
          " la discrimination est ici ", v(auc_label(ri$auc)), ". Comparez les scénarios :",
          " plus les deux distributions de l'histogramme se chevauchent, plus la courbe se",
          " rapproche de la diagonale et l'AUC de 0,5."
        ),
        P(
          tags$strong("Incertitude. "),
          "L'AUC est estimée sur un échantillon. Avec ", v(n_people(n)), " personnes par",
          " groupe, l'intervalle de confiance à 95 % (bootstrap percentile, ",
          n_people(n_boot), " rééchantillonnages) va de ", v(fmt_num(ci[1], 3)), " à ",
          v(fmt_num(ci[2], 3)), ", soit une largeur de ", v(fmt_num(ci[2] - ci[1], 3)), ".",
          ci_comment, " La largeur diminue environ comme 1/√n : quadrupler l'échantillon",
          " la divise à peu près par deux. Cochez « Afficher la variabilité d'échantillonnage » pour",
          " voir les courbes que donneraient d'autres échantillons."
        ),
        P(
          "Ce résumé a un prix : deux", paste0(vc$instr, "s"), "de même AUC peuvent différer nettement dans",
          "la zone de faibles faux positifs, qui est souvent celle qui compte en pratique."
        )
      )
    })

    output$roc_point_title <- renderText({
      paste0("Le point au seuil ", fmt_num(input$cut_point))
    })

    output$roc_point <- renderUI({
      vc <- current_vocab()
      ri <- roc_info()
      yp <- ri$youden_point
      info <- cut_stats()
      se <- info$sensitivity
      sp <- info$specificity
      fpr <- 1 - sp
      j <- se + sp - 1

      position <- if (abs(j - yp$youden) <= 0.02) {
        "Ce point se situe dans le coude, tout près du maximum de l'indice de Youden."
      } else if (fpr < yp$fpr) {
        paste("Ce point se situe à gauche du coude : le seuil est exigeant. Il limite",
              "les fausses alarmes au prix de", vc$pos, "manqués.")
      } else {
        paste("Ce point se situe à droite du coude : le seuil est permissif. Il détecte",
              "davantage de", vc$pos, "au prix de fausses alarmes.")
      }

      tagList(
        P(
          "Au seuil ", v(fmt_num(info$threshold)), ", le taux de faux positifs est de ",
          v(pct(fpr)), " et la sensibilité de ", v(pct(se)), " : le ", vc$instr, " détecte environ ",
          v(fmt_num(10 * se, 1)), " ", vc$pos, " sur 10 et déclare positifs à tort ",
          v(pct(fpr, 0)), " des ", vc$neg, "."
        ),
        P(
          position, " L'indice de Youden vaut ici J = sensibilité + spécificité − 1 = ",
          fmt_num(se, 3), " + ", fmt_num(sp, 3), " − 1 = ", v(fmt_num(j, 3)),
          ". Son maximum sur la courbe est de ", fmt_num(yp$youden, 3),
          ", atteint au seuil ", fmt_num(yp$.threshold), "."
        )
      )
    })

    output$roc_limits <- renderUI({
      vc <- current_vocab()
      ri <- roc_info()
      info <- cut_stats()
      ap <- alt_prev()
      ppv_alt <- ppv_at(ap, info$sensitivity, info$specificity)

      consequence <- if (!is.finite(info$ppv)) {
        "Aucun résultat n'est positif à ce seuil."
      } else if (info$ppv < 0.5) {
        paste0("Autrement dit, une AUC de ", fmt_num(ri$auc, 3),
               " n'empêche pas que plus de la moitié des résultats positifs soient de fausses alarmes.")
      } else {
        paste0("Avec une AUC de ", fmt_num(ri$auc, 3), ", ",
               pct(1 - info$ppv, 0), " des résultats positifs restent de fausses alarmes.")
      }

      tagList(
        P(
          "La courbe ROC ignore la prévalence : sensibilité et spécificité se calculent",
          "chacune à l'intérieur d'un seul groupe,", vc$pos, "ou", paste0(vc$neg, "."), "C'est une force, car",
          "la courbe décrit le", vc$instr, "lui-même et se transporte d'une population à l'autre.",
          "Déplacez le curseur de prévalence : la courbe ROC ne bouge pas."
        ),
        P(
          "C'est aussi une limite. Ce même point correspond, sur la courbe",
          " précision-rappel, à une précision de ", v(pct(info$ppv)),
          " lorsque la prévalence est de ", v(pct(info$prevalence, 0)), ". ",
          consequence, " Avec une prévalence de ", pct(ap, 0),
          ", la précision au même seuil serait de ", v(pct(ppv_alt)),
          ", alors que la courbe ROC resterait identique."
        ),
        P(
          "Les deux courbes se lisent donc ensemble : la ROC juge le pouvoir",
          "discriminant du", vc$instr, ", la précision-rappel juge ce que vaut un résultat",
          "positif dans la population visée."
        )
      )
    })

    output$roc_choice <- renderUI({
      vc <- current_vocab()
      ri <- roc_info()
      info <- cut_stats()
      p <- info$prevalence
      ratio <- input$cost_ratio
      m <- iso_slope()
      co <- cost_opt()
      cost_now <- cost_per_1000(1 - info$specificity, info$sensitivity, p, ratio)

      ratio_text <- if (ratio > 1) {
        tagList("un faux négatif est jugé ", v(fmt_num(ratio)), " fois plus coûteux qu'un faux positif")
      } else if (ratio < 1) {
        tagList("un faux positif est jugé ", v(fmt_num(1 / ratio)), " fois plus coûteux qu'un faux négatif")
      } else {
        tagList("les deux erreurs coûtent autant")
      }

      comparison <- if (cost_now <= co$cost * 1.01 + 0.5) {
        "Le seuil actuel est pratiquement optimal pour ces coûts et cette prévalence."
      } else if (info$threshold < co$.threshold) {
        paste0("Le seuil actuel est plus bas que l'optimum : il produirait trop de fausses",
               " alarmes pour ces coûts. Il ne deviendrait optimal que si les faux négatifs",
               " étaient jugés plus graves qu'ils ne le sont ici.")
      } else {
        paste0("Le seuil actuel est plus élevé que l'optimum : il manquerait trop de ", vc$pos,
               " pour ces coûts. Il ne deviendrait optimal que si les faux positifs étaient",
               " jugés plus graves qu'ils ne le sont ici.")
      }

      tagList(
        P("Le seuil optimal, au sens du coût attendu, se trouve là où la pente de la courbe ROC égale :"),
        P(class = "formula",
               HTML("pente = [(1 − p) / p] × (C<sub>FP</sub> / C<sub>FN</sub>)")),
        P(HTML(
          "où p est la prévalence, C<sub>FP</sub> le coût d'un faux positif et C<sub>FN</sub> celui d'un faux négatif."
        )),
        P(
          "Ici, p = ", v(pct(p, 0)), " et ", ratio_text, ". Le premier facteur vaut ",
          v(fmt_num((1 - p) / p, 1)), ", le second ", v(fmt_num(1 / ratio, 2)),
          ", d'où une pente de ", v(fmt_num(m, 2)), "."
        ),
        P(
          tags$strong("La droite d'iso-coût. "),
          "Dans le plan ROC, tous les points qui entraînent le même coût attendu sont alignés",
          " sur une droite de cette pente : c'est une droite d'iso-coût (« même coût »). Il en",
          " existe une infinité, parallèles entre elles; plus une droite est haute, plus le",
          " coût qu'elle représente est faible."
        ),
        P(
          tags$strong("Le seuil de coût minimal. "),
          "Le meilleur seuil est celui dont le point touche la droite d'iso-coût la plus",
          " haute possible. C'est le losange noir, au seuil ", v(fmt_num(co$.threshold)),
          " (sensibilité de ", v(pct(co$sensitivity, 0)), ", faux positifs : ",
          v(pct(co$fpr, 0)), "). La droite tiretée soutient la courbe à ce point; sur",
          " une courbe empirique en escalier, il s'agit d'un appui plutôt que d'une",
          " tangence au sens strict."
        ),
        P(
          tags$strong("Pourquoi cette pente ? "),
          HTML(paste0(
            "Avancer le long de la courbe vers la droite ajoute des faux positifs, qui coûtent",
            " chacun C<sub>FP</sub>, et récupère des ", vc$pos, ", qui épargnent chacun C<sub>FN</sub>.",
            " Comme il y a (1 − p)/p fois plus de ", vc$neg, " que de ", vc$pos, ",",
            " ce pas est rentable tant que la courbe monte plus vite que la pente "
          )),
          v(fmt_num(m, 2)), ". Il cesse de l'être là où la courbe devient moins raide :",
          " c'est le point d'appui. Augmentez le ratio de coûts : la droite s'aplatit",
          " et le point optimal glisse vers la droite, vers plus de détection."
        ),
        P(
          tags$strong("Et l'indice de Youden ? "),
          HTML(paste0(
            "Il correspond au cas particulier d'une pente égale à 1, c'est-à-dire lorsque",
            " p × C<sub>FN</sub> = (1 − p) × C<sub>FP</sub>. Il ignore donc",
            " la prévalence et les coûts réels. Voir aussi l'onglet Glossaire."
          ))
        ),
        P(
          tags$strong("En chiffres. "),
          "Pour 1 000 personnes, le coût attendu vaut ", v(fmt_num(cost_now, 0)),
          " unités au seuil actuel, contre ", v(fmt_num(co$cost, 0)),
          " au seuil optimal (une unité = le coût d'un faux positif). ", comparison
        ),
        tags$ul(
          LI(tags$strong(paste0(vc$broad_use, " : ")),
                  "manquer un", vc$pos1, "coûte cher, le ratio est élevé, et l'optimum descend dans le coude, voire sur le plateau."),
          LI(tags$strong(paste0(vc$strict_use, " : ")),
                  "le ratio est faible, et l'optimum remonte vers la partie verticale. Les faux positifs y restent sous 5 %, au prix d'environ ",
                  v(pct(1 - ri$steep_sens, 0)), " de ", vc$pos, " manqués.")
        )
      )
    })

    # --- Glossaire ----------------------------------------------------------

    output$glossary_context <- renderUI({
      if (case_studies[[input$case_study]]$vocab == "medical") return(NULL)
      vc <- current_vocab()
      div(
        class = "case-study-guide", style = "margin-top: 12px;",
        tags$small(
          tags$strong("Lecture dans ce cas. "),
          "Le glossaire emploie le vocabulaire du dépistage médical. Dans l'étude de cas choisie, ",
          "lisez « malades » comme « ", vc$pos, " », « non-malades » comme « ",
          vc$neg, " », « test » comme « ", vc$instr, " », « test positif » comme « ",
          tolower(vc$action_positive), " » et « maladie » comme « ", vc$outcome, " »."
        )
      )
    })

    # --- Courbe précision-rappel -------------------------------------------

    output$pr_curve <- renderPlot({
      info <- cut_stats()
      prevalence <- input$prevalence / 100
      pr_data <- pr_curve_data()

      # Étiquettes dans la marge de droite, à la hauteur où chaque courbe aboutit
      # (au rappel 1, la précision d'une courbe est égale à sa prévalence)
      end_labels <- tibble(
        y = prevalence,
        label = paste0("p = ", input$prevalence, " %"),
        colour = "#0072B2", face = "bold"
      )

      g <- ggplot(pr_data, aes(x = recall, y = precision))

      if (isTRUE(input$show_ghost)) {
        gp <- ghost_prevalences[abs(ghost_prevalences - prevalence) > 0.005]
        ghosts <- bind_rows(lapply(gp, function(q) {
          pr_points(roc_info()$tc, q) %>% mutate(prev = q)
        }))
        g <- g + geom_step(
          data = ghosts, aes(group = prev),
          colour = "grey65", linewidth = 0.7
        )
        end_labels <- bind_rows(end_labels, tibble(
          y = gp, label = paste0("p = ", round_half_up(100 * gp), " %"),
          colour = "grey45", face = "plain"
        ))
      }

      # Écarte les étiquettes trop proches les unes des autres
      end_labels <- end_labels %>% arrange(y)
      if (nrow(end_labels) > 1) {
        for (i in 2:nrow(end_labels)) {
          end_labels$y[i] <- max(end_labels$y[i], end_labels$y[i - 1] + 0.05)
        }
      }

      g <- g +
        geom_step(colour = "#0072B2", linewidth = 1) +
        geom_hline(linetype = "dashed", colour = "grey40", yintercept = prevalence)

      if (is.finite(info$ppv)) {
        nc <- natural_counts(info)
        recall_label <- paste0("Rappel\n", n_people(nc$tp), " / ", n_people(nc$sick),
                               "\n(", pct(info$sensitivity), ")")
        precision_label <- paste0("Précision\n", n_people(nc$tp), " / ", n_people(nc$tp + nc$fp),
                                  "\n(", pct(info$ppv), ")")
        g <- g +
          geom_segment(
            data = info,
            aes(x = sensitivity, xend = sensitivity, y = 0, yend = ppv),
            inherit.aes = FALSE, linetype = "dotted", linewidth = 0.55,
            colour = point_col, alpha = 0.75
          ) +
          geom_segment(
            data = info,
            aes(x = 0, xend = sensitivity, y = ppv, yend = ppv),
            inherit.aes = FALSE, linetype = "dotted", linewidth = 0.55,
            colour = point_col, alpha = 0.75
          ) +
          annotate(
            # Ancrée par le bas : l'étiquette reste au-dessus de l'axe horizontal
            "label", x = info$sensitivity, y = 0.015, vjust = 0,
            label = recall_label,
            size = 4.1, colour = point_col, fill = "white", label.size = 0.25
          ) +
          annotate(
            "label", x = 0.015, y = info$ppv,
            label = precision_label,
            hjust = 0, size = 4.1, colour = point_col, fill = "white", label.size = 0.25
          )
      }

      g <- g +
        geom_point(
          data = info,
          aes(x = sensitivity, y = ppv),
          inherit.aes = FALSE, size = 4, colour = point_col
        ) +
        {
          pt <- label_position(info$sensitivity, info$ppv, prefer_left = TRUE, bas = 0.35)
          annotate(
            "label", x = pt$x, y = pt$y, hjust = pt$hjust,
            label = paste0("Seuil = ", fmt_num(info$threshold)),
            size = 4.5, colour = point_col, fill = "white", label.size = 0.25
          )
        } +
        annotate(
          "text", x = 1.025, y = end_labels$y, label = end_labels$label,
          hjust = 0, size = 4.2, colour = end_labels$colour, fontface = end_labels$face
        ) +
        scale_x_continuous(labels = axe_virgule) +
        scale_y_continuous(labels = axe_virgule) +
        coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") +
        labs(
          x = "Rappel (sensibilité)",
          y = "Précision (valeur prédictive positive)"
        ) +
        theme_bw() +
        theme(
          axis.title = element_text(size = 15, face = "bold"),
          axis.text = element_text(size = 13),
          plot.margin = margin(10, 62, 5.5, 5.5)
        )
      g
    })

    output$pr_legend <- renderUI({
      txt <- paste0(
        "– – précision d'un ", current_vocab()$instr, " au hasard, égale à la prévalence choisie (",
        input$prevalence, " %). Chaque courbe aboutit, au rappel 1, à sa propre prévalence."
      )
      if (isTRUE(input$show_ghost)) {
        txt <- paste0(txt, " En gris : le même ", current_vocab()$instr,
                      " dans des populations où la prévalence vaut 5, 20 ou 40 %.")
      }
      P(class = "note", style = "font-style: normal;", txt)
    })

    # --- Interprétation de la courbe précision-rappel ----------------------

    output$pr_axes <- renderUI({
      vc <- current_vocab()
      tagList(
        tags$ul(
          LI(tags$strong("Axe horizontal, rappel (sensibilité) : "),
                  "parmi les vrais", vc$pos, ", la proportion que le", vc$instr, "détecte."),
          LI(tags$strong("Axe vertical, précision (valeur prédictive positive) : "),
                  "parmi les personnes déclarées positives, la proportion qui", paste0(vc$is_pos_pl, "."))
        ),
        P(
          "Chaque point de la courbe correspond à un seuil de décision. Abaisser le seuil",
          "déplace le point vers la droite : on détecte plus de", vc$pos, ", mais on fait aussi",
          "entrer plus de faux positifs, ce qui fait baisser la précision. La courbe montre",
          "donc ce que coûte, en fausses alarmes, chaque gain de sensibilité."
        ),
        P(
          "Les projections orange du point choisi donnent directement son rappel (en bas)",
          "et sa précision (à gauche). Les fractions affichées n'ont pas le même dénominateur :",
          "le rappel est calculé parmi tous les", vc$pos, ", la précision parmi tous les résultats positifs."
        )
      )
    })

    output$pr_shape <- renderUI({
      vc <- current_vocab()
      pr <- pr_curve_data()
      p <- input$prevalence / 100
      rec_at <- function(min_prec) {
        vals <- pr$recall[pr$precision >= min_prec - 1e-9]
        if (length(vals)) max(vals) else NA_real_
      }
      r100 <- rec_at(1)
      r90 <- rec_at(0.90)
      r50 <- rec_at(0.50)

      start_text <- if (is.finite(r100) && r100 >= 0.02) {
        tagList("Jusqu'à un rappel d'environ ", v(pct(r100, 0)), ", la précision vaut 100 %.",
                " Les cas auxquels le ", vc$instr, " attribue les scores les plus élevés sont tous de vrais ",
                vc$pos, " : le ", vc$instr, " est très fiable pour ses cas « évidents ».")
      } else {
        paste0("La précision n'atteint pratiquement jamais 100 % : même les scores les plus élevés comprennent des ", vc$neg, ".")
      }

      plateau_text <- if (is.finite(r90) && r90 >= 0.02) {
        if (is.finite(r100) && r90 - r100 < 0.02) {
          tagList("Elle chute ensuite rapidement sous 90 %. ")
        } else {
          tagList("La précision reste d'au moins 90 % jusqu'à un rappel d'environ ", v(pct(r90, 0)), ". ")
        }
      } else {
        "Avec cette prévalence, la précision n'atteint jamais durablement 90 %. "
      }

      descent_text <- if (!is.finite(r50) || r50 < 0.02) {
        "La précision reste sous 50 % pour presque tous les seuils : chaque résultat positif est plus souvent une fausse alarme qu'un vrai cas."
      } else if (r50 >= 1 - 1e-9) {
        paste0("La précision reste au-dessus de 50 % même lorsque tous les ", vc$pos, " sont détectés.")
      } else {
        tagList("Au-delà d'un rappel d'environ ", v(pct(r50, 0)),
                ", moins d'un résultat positif sur deux ", vc$is_pos1, ".")
      }

      tagList(
        P(tags$strong("Le début, en haut à gauche. "), start_text),
        P(tags$strong("Le plateau puis la descente. "), plateau_text, descent_text),
        P(
          tags$strong("L'extrémité droite. "),
          "Avec un seuil minimal, tout le monde est déclaré positif. Le rappel vaut alors 1",
          " et la précision tombe exactement à la prévalence, ", v(pct(p, 0)), ". La ligne",
          " pointillée représente ainsi un classement sans aucun pouvoir discriminant.",
          " Plus la courbe s'en éloigne vers le haut, meilleur est le ", vc$instr, "."
        ),
        P(
          tags$strong("Les marches d'escalier. "),
          "Elles viennent du caractère empirique de la courbe, calculée sur un échantillon",
          "fini. Chaque marche correspond à une ou plusieurs personnes qui franchissent le seuil."
        )
      )
    })

    output$pr_point_title <- renderText({
      paste0("Le point au seuil ", fmt_num(input$cut_point), " : la leçon principale")
    })

    output$pr_point <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      se <- info$sensitivity
      sp <- info$specificity

      # Même arrondi cohérent que dans le tableau « Conséquences du seuil choisi »
      nc <- natural_counts(info)
      n_sick <- nc$sick
      n_healthy <- nc$healthy
      tp <- nc$tp
      fn <- nc$fn
      fp <- nc$fp
      tn <- nc$tn

      headline <- if (!is.finite(info$ppv)) {
        "aucun résultat n'est positif à ce seuil."
      } else if (info$ppv < 0.5) {
        if (se >= 0.8 && sp >= 0.8) {
          tagList(tags$strong(paste("moins d'un positif sur deux", vc$is_pos1), .noWS = "outside"),
                  ", alors que la sensibilité et la spécificité dépassent toutes deux 80 %.")
        } else {
          tagList(tags$strong(paste("moins d'un positif sur deux", vc$is_pos1), .noWS = "outside"), ".")
        }
      } else if (fp == 0) {
        paste0("tous les résultats positifs correspondent à de vrais ", vc$pos, ".")
      } else {
        tagList("environ ", v(round_half_up(10 * info$ppv)), " positifs sur 10 ", vc$is_pos_pl, ".")
      }

      bayes_conclusion <- if (fp > tp) {
        "Les faux positifs sont donc plus nombreux que les vrais : c'est le théorème de Bayes, rendu visible."
      } else if (fp == 0) {
        paste0("Aucune fausse alarme, mais au prix de ", n_people(fn), " ",
               plural(fn, paste(vc$pos1, "manqué"), paste(vc$pos, "manqués")), " sur ", n_people(n_sick), ".")
      } else {
        paste0("Les vrais positifs l'emportent, mais ", pct(1 - info$ppv, 0),
               " des positifs restent de fausses alarmes. Réduisez la prévalence pour voir ce rapport s'inverser.")
      }

      npv_text <- if (info$prevalence <= 0.20) {
        tagList("À l'inverse, un résultat négatif est très informatif lorsque ", vc$event, " est rare :",
                " la valeur prédictive négative atteint ", v(pct(info$npv)), ".")
      } else {
        tagList("La valeur prédictive négative, qui dit ce que vaut un résultat négatif, est de ",
                v(pct(info$npv)), ".")
      }

      bayes_table <- tags$table(
        class = "bayes",
        tags$tr(tags$th(""), tags$th(vc$action_positive), tags$th(vc$action_negative), tags$th("Total")),
        tags$tr(tags$td(vc$group_positive), tags$td(class = "tp", n_people(tp)), tags$td(class = "fn", n_people(fn)),
                tags$td(n_people(n_sick))),
        tags$tr(tags$td(vc$group_negative), tags$td(class = "fp", n_people(fp)), tags$td(class = "tn", n_people(tn)),
                tags$td(n_people(n_healthy))),
        tags$tr(tags$td(tags$strong("Total")), tags$td(tags$strong(n_people(tp + fp))),
                tags$td(tags$strong(n_people(fn + tn))), tags$td(tags$strong("1 000")))
      )

      tagList(
        P(
          "Au seuil ", v(fmt_num(info$threshold)), ", le rappel est de ", v(pct(se)),
          " et la précision de ", v(pct(info$ppv)), " : ", headline
        ),
        P(
          tags$strong("Deux dénominateurs différents. "),
          "Le rappel vaut ", v(n_people(tp)), " / ", v(n_people(n_sick)), " = ",
          v(pct(se)), " : parmi les ", vc$pos, ", combien sont détectés. La précision vaut ",
          v(n_people(tp)), " / ", v(n_people(tp + fp)), " = ", v(pct(info$ppv)),
          " : parmi les résultats positifs, combien sont corrects."
        ),
        P("Transposé sur 1 000 personnes avec une prévalence de ", v(pct(info$prevalence, 0)), " :"),
        bayes_table,
        P(
          "La précision vaut ", n_people(tp), " / ", n_people(tp + fp), " ≈ ", v(pct(info$ppv)),
          " et la spécificité ", n_people(tn), " / ", n_people(n_healthy), " ≈ ", v(pct(sp)), "."
        ),
        P(
          "Les ", pct(1 - sp, 0), " d'erreurs sur ", n_people(n_healthy),
          " ", vc$neg, " produisent ", v(n_people(fp)), plural(fp, " faux positif", " faux positifs"),
          ", alors que les ", pct(se, 0), " de réussite sur ", n_people(n_sick),
          " ", vc$pos, " produisent ", v(n_people(tp)), plural(tp, " vrai positif", " vrais positifs"),
          ". ", bayes_conclusion
        ),
        P(npv_text)
      )
    })

    output$pr_roc <- renderUI({
      info <- cut_stats()
      vc <- current_vocab()
      ap <- alt_prev()
      ppv_alt <- ppv_at(ap, info$sensitivity, info$specificity)
      tagList(
        P(
          "La courbe ROC croise sensibilité et spécificité. Ces deux quantités ne dépendent",
          "pas de la prévalence, si bien que la ROC peut donner une image flatteuse d'un", paste0(vc$instr, "."),
          "La courbe précision-rappel montre plutôt ce que vivra", vc$decider,
          "devant un résultat positif, dans la population visée."
        ),
        P(
          "Le même ", vc$instr, ", appliqué à une population où la prévalence serait de ", v(pct(ap, 0)),
          ", aurait au seuil actuel une précision de ", v(pct(ppv_alt)), " au lieu de ",
          v(pct(info$ppv)), ", alors que sa courbe ROC resterait identique. Faites l'essai :",
          " déplacez le curseur de prévalence et observez que seule cette courbe bouge, ou",
          " cochez « Afficher le même modèle à d'autres prévalences » pour voir d'un coup d'œil les",
          " courbes à 5, 20 et 40 % : plus ", vc$event, " est rare, plus la courbe s'affaisse."
        )
      )
    })

    output$pr_practice <- renderUI({
      vc <- current_vocab()
      pr <- pr_curve_data()
      vals <- pr$recall[pr$precision >= 0.90 - 1e-9]
      r90 <- if (length(vals)) max(vals) else NA_real_

      strict_text <- if (is.finite(r90) && r90 >= 0.02) {
        tagList("on remonte le seuil vers la zone où la précision dépasse 90 %, ce qui limite le rappel à environ ",
                v(pct(r90, 0)), " : on accepte de manquer environ ", v(pct(1 - r90, 0)), " des ", vc$pos, ".")
      } else {
        paste0("avec cette prévalence, aucun seuil ne permet d'atteindre durablement 90 % de précision : ",
               vc$confirm, " devient indispensable.")
      }

      tagList(
        P("Le choix du seuil dépend de l'usage du", paste0(vc$instr, " :")),
        tags$ul(
          LI(tags$strong(paste0(vc$broad_use, " : ")),
                  "on privilégie le rappel, quitte à confirmer ensuite les positifs par", paste0(vc$second_check, ".")),
          LI(tags$strong(paste0(vc$strict_use, " : ")), strict_text)
        ),
        P(
          "La courbe ne désigne pas le « bon » seuil. Elle rend explicite le compromis à",
          "arbitrer selon les coûts relatifs des deux types d'erreurs : la règle « coût",
          "attendu minimal » et la droite d'iso-coût de l'onglet ROC le formalisent."
        )
      )
    })
  }

shinyApp(ui, server)

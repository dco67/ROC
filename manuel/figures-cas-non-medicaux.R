# Figures du chapitre 10 : criminologie, marketing et éducation.
# Exécuter depuis la racine du manuel : les PNG seront créés dans chapters/images/.

library(ggplot2)
library(dplyr)

image_dir <- file.path("chapters", "images")
if (!dir.exists(image_dir)) stop("Exécutez ce script depuis la racine du manuel.")

theme_case <- theme_bw(base_size = 13) + theme(
  plot.title = element_text(face = "bold", size = 16),
  axis.title = element_text(face = "bold"),
  legend.position = "top",
  panel.grid.minor = element_blank()
)

# Même scénario « Moyen » et même échantillon de référence que l'application.
set.seed(124254)
positive <- rbeta(1000, 2.5, 2.5)
negative <- rbeta(1000, 1.5, 4)
thresholds <- seq(0, 1, by = 0.01)

grid <- tibble(
  threshold = thresholds,
  sensitivity = vapply(thresholds, function(t) mean(positive >= t), numeric(1)),
  specificity = vapply(thresholds, function(t) mean(negative < t), numeric(1))
) |> mutate(fpr = 1 - specificity)

costs <- function(p, ratio) {
  grid |> mutate(cost = 1000 * ((1 - p) * fpr + p * ratio * (1 - sensitivity)))
}

optimum <- function(p, ratio) {
  costs(p, ratio) |> arrange(cost, desc(threshold)) |> slice(1)
}

# Cas 4 : la même ROC, deux conséquences d'erreur différentes.
p4 <- 0.30
uses <- tibble(
  ratio = c(4, 0.5),
  label = c("Soutien proposé : R = 4", "Mesure restrictive : R = 0,5"),
  colour = c("#D55E00", "#6A3D9A")
) |> rowwise() |> mutate(
  opt = list(optimum(p4, ratio)),
  slope = ((1 - p4) / p4) / ratio,
  intercept = opt$sensitivity - slope * opt$fpr
) |> ungroup() |> mutate(
  fpr = vapply(opt, `[[`, numeric(1), "fpr"),
  sensitivity = vapply(opt, `[[`, numeric(1), "sensitivity"),
  threshold = vapply(opt, `[[`, numeric(1), "threshold"),
  label_y = pmin(pmax(sensitivity + c(0.07, -0.07), 0.03), 0.97)
)

p4_plot <- ggplot(grid |> arrange(fpr), aes(fpr, sensitivity)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  geom_step(colour = "#0072B2", linewidth = 1.1) +
  geom_abline(data = uses, aes(intercept = intercept, slope = slope, colour = label),
              linetype = "longdash", linewidth = 0.8) +
  geom_point(data = uses, aes(fpr, sensitivity, colour = label), size = 3.5) +
  geom_label(data = uses, aes(fpr, label_y,
             label = paste0("seuil ", format(threshold, nsmall = 2, decimal.mark = ","))),
             size = 3.8, label.size = 0.2, show.legend = FALSE) +
  scale_colour_manual(values = setNames(uses$colour, uses$label), name = NULL) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Même score, deux décisions en criminologie",
       x = "Taux de faux positifs (1 − spécificité)", y = "Sensibilité") +
  theme_case
ggsave(file.path(image_dir, "fig-cas4-roc.png"), p4_plot, width = 8.3, height = 5.5, dpi = 220)

# Cas 5 : le point précision-rappel traduit le ciblage de la campagne.
p5 <- 0.05
o5 <- optimum(p5, 3) |> mutate(
  ppv = (p5 * sensitivity) / (p5 * sensitivity + (1 - p5) * fpr)
)
pr <- grid |> mutate(
  recall = sensitivity,
  precision = (p5 * sensitivity) / (p5 * sensitivity + (1 - p5) * fpr)
) |> filter(is.finite(precision)) |> arrange(recall)
n_buyers <- round(1000 * p5)
tp5 <- round(n_buyers * o5$sensitivity)
fp5 <- round((1000 - n_buyers) * (1 - o5$specificity))

p5_plot <- ggplot(pr, aes(recall, precision)) +
  geom_hline(yintercept = p5, linetype = "dashed", colour = "grey45") +
  geom_step(colour = "#0072B2", linewidth = 1.1) +
  geom_segment(data = o5, aes(x = sensitivity, xend = sensitivity, y = 0, yend = ppv),
               inherit.aes = FALSE, linetype = "dotted", colour = "#D55E00", linewidth = 0.8) +
  geom_segment(data = o5, aes(x = 0, xend = sensitivity, y = ppv, yend = ppv),
               inherit.aes = FALSE, linetype = "dotted", colour = "#D55E00", linewidth = 0.8) +
  geom_point(data = o5, aes(sensitivity, ppv), inherit.aes = FALSE,
             colour = "#D55E00", size = 3.8) +
  annotate("label", x = o5$sensitivity, y = 0.08,
           label = paste0("Acheteurs joints
", tp5, " / ", n_buyers),
           colour = "#D55E00", size = 3.8, label.size = 0.2) +
  annotate("label", x = 0.02, y = o5$ppv,
           label = paste0("Contacts qui achètent
", tp5, " / ", tp5 + fp5),
           hjust = 0, colour = "#D55E00", size = 3.8, label.size = 0.2) +
  annotate("label", x = o5$sensitivity + 0.12, y = o5$ppv - 0.08,
           label = paste0("Seuil = ", format(o5$threshold, nsmall = 2, decimal.mark = ",")),
           colour = "#D55E00", size = 3.8, label.size = 0.2) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Cibler une offre : précision et rappel",
       x = "Rappel : part des acheteurs joints",
       y = "Précision : part des contacts qui achètent") +
  theme_case
ggsave(file.path(image_dir, "fig-cas5-pr.png"), p5_plot, width = 8.3, height = 5.5, dpi = 220)

# Cas 6 : les coûts rendent visible la politique implicite d'admission.
p6 <- 0.40
ratios6 <- c(0.5, 1, 4)
ratio_labels <- c("R = 0,5 : éviter les admissions à risque",
                  "R = 1 : poids égal", "R = 4 : favoriser l'accès")
curves6 <- bind_rows(lapply(seq_along(ratios6), function(i) {
  costs(p6, ratios6[i]) |> mutate(ratio = factor(ratio_labels[i], levels = ratio_labels))
}))
optima6 <- bind_rows(lapply(seq_along(ratios6), function(i) {
  optimum(p6, ratios6[i]) |> mutate(ratio = factor(ratio_labels[i], levels = ratio_labels))
}))

p6_plot <- ggplot(curves6, aes(threshold, cost, colour = ratio)) +
  geom_line(linewidth = 1) +
  geom_point(data = optima6, aes(threshold, cost, colour = ratio), size = 3.2) +
  geom_vline(data = optima6, aes(xintercept = threshold, colour = ratio),
             linetype = "dotted", alpha = 0.7) +
  scale_colour_manual(values = c("#6A3D9A", "#0072B2", "#D55E00"), name = NULL) +
  labs(title = "Éducation : le ratio de coûts déplace le seuil optimal",
       x = "Seuil de décision", y = "Coût attendu pour 1 000 candidats") +
  theme_case
ggsave(file.path(image_dir, "fig-cas6-couts.png"), p6_plot, width = 8.3, height = 5.5, dpi = 220)

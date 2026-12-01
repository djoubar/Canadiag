# =================================================================================================
#
#                  ROC CURVES SUPERPOSÉES — MÊME MODÈLE, DEUX ÉCHANTILLONS (mids ou data.frame)
#
# =================================================================================================

library(tidyverse)
library(mice)
library(pROC)
library(yardstick)
library(patchwork)

predict.score_model <- function(object, newdata, type = c("response", "link"), ...) {
  type <- match.arg(type)
  lp <- object$linear_predictor(newdata)
  if (type == "response") plogis(lp) else lp
}

# ------------------
# Paramètres
# ------------------
model <- readRDS("model_score.rds")
outcome <- "resultat_candida_def"
seuil <- 0.01

# Nom affiché = chemin du fichier (objet mids OU data.frame complet)
echantillons <- c(
  "Dérivation" = "donnees/df_impute_icp.rds",
  "Validation" = "donnees/df_impute_slg.rds" #
)

couleurs <- c("Dérivation" = "#1f4e79", "Validation" = "#c0392b")

# ------------------
# Fonctions utilitaires
# ------------------

# Si le modèle est un mira, on prend l'analyse i (recyclée si les m diffèrent)
get_model <- function(i) {
  if (inherits(model, "mira")) {
    k <- length(model$analyses)
    model$analyses[[((i - 1) %% k) + 1]]
  } else {
    model
  }
}

# Liste des jeux complets : m jeux si mids, 1 seul sinon
jeux_complets <- function(data) {
  if (inherits(data, "mids")) map(seq_len(data$m), \(i) complete(data, i)) else list(data)
}

# Prédictions sur chaque jeu imputé
predire_echantillon <- function(data) {
  jeux <- jeux_complets(data)
  imap(jeux, \(d, i) {
    truth <- as.factor(d[[outcome]])
    lv <- levels(truth)
    prediction <- as.numeric(predict(get_model(i), newdata = d, type = "response"))
    tibble(
      .imp = i,
      truth = truth,
      prediction = prediction,
      prediction_class = factor(if_else(prediction >= seuil, lv[2], lv[1]), levels = lv)
    )
  }) |>
    list_rbind()
}

# AUC poolée (règles de Rubin sur logit(AUC), variance DeLong + méthode delta)
pooler_auc <- function(df_roc) {
  m <- n_distinct(df_roc$.imp)

  auc_by_imp <- df_roc |>
    group_split(.imp) |>
    map(\(d) {
      r <- roc(d$truth, d$prediction, levels = levels(d$truth), direction = "<", quiet = TRUE)
      a <- as.numeric(auc(r))
      v <- var(r, method = "delong")
      tibble(auc = a, logit_auc = qlogis(a), var_logit = v / (a * (1 - a))^2)
    }) |>
    list_rbind()

  if (m > 1) {
    pooled <- pool.scalar(
      Q = auc_by_imp$logit_auc,
      U = auc_by_imp$var_logit,
      n = nrow(df_roc) / m,
      k = 1
    )
    qbar <- pooled$qbar
    t <- pooled$t
    df <- pooled$df
  } else {
    # Pas d'imputation : IC DeLong classique sur l'échelle logit
    qbar <- auc_by_imp$logit_auc
    t <- auc_by_imp$var_logit
    df <- Inf
  }

  q_crit <- if (is.finite(df)) qt(0.975, df) else qnorm(0.975)
  tibble(
    m = m,
    n = nrow(df_roc) / m,
    logit_auc = qbar,
    var_logit = t,
    estimate = plogis(qbar),
    lower = plogis(qbar - q_crit * sqrt(t)),
    upper = plogis(qbar + q_crit * sqrt(t))
  )
}

# ------------------
# Calculs pour chaque échantillon
# ------------------
df_roc <- echantillons |>
  map(\(path) predire_echantillon(readRDS(path))) |>
  list_rbind(names_to = "echantillon") |>
  mutate(echantillon = factor(echantillon, levels = names(echantillons)))

auc_pooled <- df_roc |>
  group_split(echantillon) |>
  set_names(levels(df_roc$echantillon)) |>
  map(pooler_auc) |>
  list_rbind(names_to = "echantillon") |>
  mutate(
    echantillon = factor(echantillon, levels = names(echantillons)),
    label = sprintf(
      "%s (n = %d) : AUC = %.2f [IC95 %.2f – %.2f]",
      echantillon,
      round(n),
      estimate,
      lower,
      upper
    )
  )
print(auc_pooled)

# ------------------
# Comparaison des AUC (échantillons indépendants : pas de patients communs)
# z = (logit AUC1 - logit AUC2) / sqrt(T1 + T2)
# ------------------
comparaison <- with(auc_pooled, {
  diff <- logit_auc[1] - logit_auc[2]
  se <- sqrt(var_logit[1] + var_logit[2])
  z <- diff / se
  tibble(diff_logit = diff, se = se, z = z, p_value = 2 * pnorm(-abs(z)))
})
print(comparaison)

# ------------------
# Courbes ROC
# ------------------
roc_by_imp <- df_roc |>
  group_by(echantillon, .imp) |>
  roc_curve(truth, prediction, event_level = "second")

roc_stacked <- df_roc |>
  group_by(echantillon) |>
  roc_curve(truth, prediction, event_level = "second")

labels_legende <- set_names(auc_pooled$label, auc_pooled$echantillon)

fig_roc <- ggplot(mapping = aes(x = 1 - specificity, y = sensitivity, colour = echantillon)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  geom_path(
    data = roc_by_imp,
    mapping = aes(group = interaction(echantillon, .imp)),
    alpha = 0.15,
    linewidth = 0.4,
    show.legend = FALSE
  ) +
  geom_path(data = roc_stacked, linewidth = 1) +
  annotate(
    "text",
    x = 0.97,
    y = 0.05,
    hjust = 1,
    size = 4,
    label = sprintf(
      "Comparaison des AUC : p = %s",
      format.pval(comparaison$p_value, digits = 2, eps = 0.001)
    )
  ) +
  scale_colour_manual(values = couleurs, labels = labels_legende, name = NULL) +
  coord_equal() +
  labs(x = "Non spécificité", y = "Sensibilité") +
  theme_classic() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.55, 0.22),
    legend.background = element_rect(fill = alpha("white", 0.8), colour = NA),
    legend.text = element_text(size = 10)
  )

# ------------------
# Matrices de confusion moyennes (une par échantillon)
# ------------------
cm_plots <- df_roc |>
  group_split(echantillon) |>
  map(\(d) {
    nom <- as.character(unique(d$echantillon))
    m <- n_distinct(d$.imp)
    cm <- d |> conf_mat(prediction_class, truth)
    cm$table <- round(cm$table / m, 1)
    autoplot(cm, type = "heatmap") +
      labs(title = nom) +
      theme(plot.title = element_text(colour = couleurs[[nom]], face = "bold", hjust = 0.5))
  })

fig_finale <- fig_roc /
  wrap_plots(cm_plots, nrow = 1) +
  plot_layout(heights = c(3, 1)) +
  plot_annotation(
    caption = sprintf(
      "Courbes grises claires : chaque imputation — matrices de confusion moyennes (seuil = %.2f)",
      seuil
    )
  )

fig_finale

# ggsave("roc_deux_echantillons.png", fig_finale, width = 8, height = 10, dpi = 300)

# =================================================================================================
#
#                                   ROC CURVE — IMPUTATION MULTIPLE (mids)
#
# =================================================================================================

library(tidyverse)
library(mice)
library(pROC)
library(yardstick)

predict.score_model <- function(object, newdata, type = c("response", "link"), ...) {
  type <- match.arg(type)
  lp <- object$linear_predictor(newdata)
  if (type == "response") plogis(lp) else lp
}

get_model <- function(i) {
  if (inherits(model, "mira")) model$analyses[[i]] else model
}

dataset_reference <- readRDS("donnees/df_impute_slg.rds")
model <- readRDS("model_score.rds")
outcome <- "resultat_candida_def"
seuil <- 0.5
m <- dataset_reference$m

# ------------------
# Prédictions sur chaque jeu imputé
# ------------------
df_roc <- map(seq_len(m), \(i) {
  d <- complete(dataset_reference, i)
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

# ------------------
# AUC poolée (règles de Rubin sur logit(AUC))
# ------------------
auc_by_imp <- df_roc |>
  group_split(.imp) |>
  map(\(d) {
    r <- roc(d$truth, d$prediction, levels = levels(d$truth), direction = "<", quiet = TRUE)
    a <- as.numeric(auc(r))
    v <- var(r, method = "delong")
    tibble(
      auc = a,
      logit_auc = qlogis(a),
      var_logit = v / (a * (1 - a))^2 # méthode delta
    )
  }) |>
  list_rbind()

pooled <- pool.scalar(
  Q = auc_by_imp$logit_auc,
  U = auc_by_imp$var_logit,
  n = nrow(df_roc) / m,
  k = 1
)

q_crit <- if (is.finite(pooled$df)) qt(0.975, pooled$df) else qnorm(0.975)
auc_pooled <- tibble(
  estimate = plogis(pooled$qbar),
  lower = plogis(pooled$qbar - q_crit * sqrt(pooled$t)),
  upper = plogis(pooled$qbar + q_crit * sqrt(pooled$t))
)
print(auc_pooled)

# ------------------
# Matrice de confusion moyenne
# ------------------
cm <- df_roc |> conf_mat(prediction_class, truth)
cm$table <- round(cm$table / m, 1)

# ------------------
# Figure
# ------------------
roc_by_imp <- df_roc |>
  group_by(.imp) |>
  roc_curve(truth, prediction, event_level = "second")

roc_stacked <- df_roc |>
  roc_curve(truth, prediction, event_level = "second")

fig_roc <- ggplot(mapping = aes(x = 1 - specificity, y = sensitivity)) +
  geom_path(
    data = roc_by_imp,
    mapping = aes(group = .imp),
    colour = "grey70",
    alpha = 0.6,
    linewidth = 0.4
  ) +
  geom_path(data = roc_stacked, linewidth = 1) +
  geom_text(
    data = auc_pooled,
    mapping = aes(
      label = sprintf("AUC poolée = %.2f\n[IC95 %.2f – %.2f]", estimate, lower, upper)
    ),
    x = 0.2,
    y = 0.85,
    size = 5,
    inherit.aes = FALSE
  ) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  coord_equal() +
  labs(
    x = "Non spécificité",
    y = "Sensibilité",
    caption = sprintf("%d imputations — matrice de confusion moyenne (seuil = %.2f)", m, seuil)
  ) +
  theme_classic() +
  annotation_custom(
    grob = cm |>
      autoplot(type = "heatmap") |>
      ggplotGrob(),
    xmin = 0.65,
    xmax = 1.05,
    ymin = 0.05,
    ymax = 0.45
  )

fig_roc

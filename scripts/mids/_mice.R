#  =============================================================================
#
#                                  M2MSR_MICE
#
# ==============================================================================

library(tidyverse)
library(mice)
library(miceadds)

# if (!exists("df_base")) {
source("scripts/df/_setup.R")
# }

df_imp <- df_base |>
  select(
    -c(
      all_of(starts_with("date")),
      deces_rea,
      # demo_centre,
      # demo_uf,
      date_sortie_rea,
      # date_candidemie,
      adm_choc,
      all_of(starts_with("adm_sofa")),
      all_of(starts_with("hc_sofa")),
      adm_leuco_min,
      adm_lactates_moy,
      adm_lactates_max,
      adm_neutro_min,
      adm_lympho_min,
      adm_diurese_tot,
      hc_diurese_tot,
      hc_leuco_min,
      hc_neutro_min,
      hc_lympho_min,
      adm_pfio2_min,
      hc_choc,
      hc_pfio2_min,
      hc_lactates_max,
      hc_glucanes_max,
      hc_mannanes_max,
      hospit_lymphopenie_duree
    )
  ) |>
  # filter(demo_centre == "ICP") |>
  droplevels() |>
  select(where(\(x) n_distinct(x, na.rm = TRUE) > 1)) |>
  mutate(
    demo_atcd_diabete = ifelse(
      is.na(demo_atcd_diabete),
      "Non",
      demo_atcd_diabete
    ),
    demo_atcd_tumeur = ifelse(
      is.na(demo_atcd_tumeur),
      "Non",
      demo_atcd_tumeur
    )
  )

# ==============================================================================
# Visualisation des données manquantes
# ==============================================================================
# df_num <- sapply(df_imp, as.numeric)
# cormat <- cor(df_num, use = "pair", method = "spearman")
# corrplot::corrplot(cormat, method = 'square', type = 'lower')

# ==============================================================================
# Matrice de prédiction
# ==============================================================================
# ── 1. Inspecter la matrice de prédicteurs générée ───────────────────────────
ini <- mice(df_imp, maxit = 0)
pred <- quickpred(df_imp)
rowSums(pred)
pred["iep", ] <- 0
pred[, "iep"] <- -2
# pred[, "id_hemoc"] <- 0
pred[, "groupehc"] <- 0

# ==============================================================================
# Imputations
# ==============================================================================

imp <- mice(
  df_imp,
  m = 5,
  defaultMethod = c("2l.pmm", "2l.bin"),
  predictorMatrix = pred,
  maxit = 20,
  autoscale = TRUE
)
plot(imp)
densityplot(imp)

# ==============================================================================
# Sauvegarde
# ==============================================================================

saveRDS(imp, file = "donnees/df_impute.rds")

# ==============================================================================
# A tester 1
#===============================================================================

# imp_long <- complete(imp, action = "long", include = TRUE)
# imp_long %>%
#   filter(.imp > 0) %>%
#   select(-.imp, -.id, -id_hemoc) %>%
#   tbl_summary(
#     by = "resultat_candida_def",
#     missing = "no"
#   ) %>%
#   add_n() %>%
#   add_p()

# ==============================================================================
# A tester 2
#===============================================================================

# imp_stacked <- complete(imp, action = "long", include = FALSE) %>%
#   select(-.imp, -.id)

# imp_stacked %>%
#   tbl_summary(
#     by = resultat_candida_def,
#     missing = "no",
#     statistic = list(
#       all_continuous() ~ "{mean} ({sd})",
#       all_categorical() ~ "{n} ({p}%)"
#     )
#   ) %>%
#   add_p() %>%
#   bold_p(t = 0.05) %>%
#   bold_labels()

# ==============================================================================
# A tester 3
#===============================================================================

# imp$predictorMatrix
# densityplot(imp$method)
# imp$loggedEvents
# imp$method
# densityplot(imp)
# table(df_imp$hc_ktd)
# colSums(is.na(df_imp))

cbind(
  "# NA" = sort(colSums(is.na(df_train))),
  "% NA" = round(sort(colMeans(is.na(df_train))) * 100, 2)
)

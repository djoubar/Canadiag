# -------------------------------------------------------------------------------------------------
#
#                                    HEYMANS VARIABLE SELECTION
#
# -------------------------------------------------------------------------------------------------

library(tidyverse)
library(mice)
library(rsample)
library(future)
library(furrr)

# # Parallélisation : un worker par cœur disponible (moins un pour garder la main)
# n_workers <- max(1, parallelly::availableCores() - 1)
# plan(multisession, workers = n_workers)

seed <- 63

<<<<<<< HEAD
imp <- readRDS("donnees/df_impute_icp.rds")
df_base <- complete(imp, 1)
=======
df_base <- readRDS("donnees/df_clean.rds")

imp <- readRDS("donnees/df_impute_icp.rds")
>>>>>>> 0d9bcc6588f1111f9d520b0099d851e59b1b7024

m <- imp$m

# -------------------------------------------------------------------------------------------------
# 1/ Bootstrapper 200 échantillons sur "m" jeux
# -------------------------------------------------------------------------------------------------
n_boot <- 10

boot_un_jeu <- function(df, n_boot, seed) {
  set.seed(seed)
  if ("iep" %in% names(df)) {
    group_bootstraps(df, group = iep, times = n_boot)
  } else {
    bootstraps(df, times = n_boot)
  }
}

boot_mids <- tibble(.imp = seq_len(imp$m)) |>
  mutate(
    data = map(.imp, \(i) complete(imp, action = i)),
    boot = future_map(
      data,
      \(d) boot_un_jeu(d, n_boot = n_boot, seed = seed),
      .options = furrr_options(seed = NULL, packages = "rsample")
    )
  ) |>
  select(-data)

# Format long : une ligne par (imputation x bootstrap) -> m * n_boot lignes
boot_long <- boot_mids |>
  unnest(boot) |>
  rename(.boot = id)

message(sprintf(
  "[Heymans] %d imputations x %d bootstraps = %d échantillons",
  imp$m,
  n_boot,
  nrow(boot_long)
))

# -------------------------------------------------------------------------------------------------
# 2/ Sélection ascendante stepwise (AIC) sur chaque échantillon bootstrap
# -------------------------------------------------------------------------------------------------
outcome <- "resultat_candida_def"
candidats <- setdiff(names(imp$data), c("resultat_candida_def", "iep"))

stepwise_un_echantillon <- function(split) {
  d <- analysis(split)
  d$y <- as.integer(d[[outcome]] == "Positive")

  mod_vide <- glm(y ~ 1, data = d, family = binomial)
  mod_final <- step(
    mod_vide,
    scope = reformulate(candidats, response = "y"),
    direction = "forward",
    trace = 0
  )

  attr(terms(mod_final), "term.labels")
}

boot_long <- boot_long |>
  mutate(
    vars_retenues = future_map(
      splits,
      stepwise_un_echantillon,
      .options = furrr_options(
        seed = NULL,
        packages = "rsample",
        globals = c("outcome", "candidats")
      ),
      .progress = TRUE
    )
  )

# Fréquence de sélection de chaque variable sur les m * n_boot échantillons
freq_selection <- boot_long |>
  select(.imp, .boot, vars_retenues) |>
  unnest(vars_retenues) |>
  count(vars_retenues, name = "n") |>
  mutate(freq = n / nrow(boot_long)) |>
  arrange(desc(freq))

<<<<<<< HEAD
freq_selection

# Retour au mode séquentiel (libère les workers)
# plan(sequential)
=======
saveRDS(freq_selection, "freq_selection.rds")
# freq_selection
>>>>>>> 0d9bcc6588f1111f9d520b0099d851e59b1b7024

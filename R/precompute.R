# Precompute all summaries served by the app and the static site.
# Inputs are the per repetition result files in data-raw. Outputs are small
# aggregated tables in app/data. Rerun this after adding new results.

library(readr)
library(dplyr)
library(tidyr)
library(rsimsum)

root <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
raw_dir <- file.path(root, "data-raw")
out_dir <- file.path(root, "app", "data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ds_models <- read_csv(file.path(raw_dir, "models_small.csv.gz"), show_col_types = FALSE)
ds_energy <- read_csv(file.path(raw_dir, "energy_small.csv.gz"), show_col_types = FALSE)
ds_cors <- read_csv(file.path(raw_dir, "cors_small.csv.gz"), show_col_types = FALSE)

scenarios <- ds_models %>% distinct(ate_exp, mech, phi, weight)
message(nrow(scenarios), " scenario combinations found")

# Model performance summaries, one simsum call per scenario -------------------

perf <- purrr::pmap_dfr(scenarios, function(ate_exp, mech, phi, weight) {
  df <- ds_models %>%
    filter(ate_exp == !!ate_exp, mech == !!mech, phi == !!phi, weight == !!weight)
  sims <- rsimsum::simsum(
    df, "estimate", "std.error",
    true = log(ate_exp), methodvar = "method", by = "dgm"
  )
  sims$summ %>%
    filter(stat %in% c("bias", "rbias", "empse", "modelse", "cover")) %>%
    group_by(method, dgm, stat) %>%
    summarise(est = mean(est), mcse = mean(mcse), .groups = "drop") %>%
    pivot_wider(names_from = stat, values_from = c(est, mcse), names_glue = "{stat}_{.value}") %>%
    mutate(ate_exp = ate_exp, mech = mech, phi = phi, weight = weight)
})

# n per group, used for the coverage confidence intervals
n_tbl <- ds_models %>%
  count(ate_exp, mech, phi, weight, dgm, method, name = "n")
perf <- perf %>% left_join(n_tbl, by = c("ate_exp", "mech", "phi", "weight", "dgm", "method"))

write_csv(perf, file.path(out_dir, "perf_summary.csv.gz"))

# Covariate balance summaries -------------------------------------------------

ess_tbl <- ds_energy %>%
  rename(eps_A = energy_A, eps_C = energy_X) %>%
  group_by(ate_exp, mech, phi, weight, dgm, method) %>%
  summarise(
    Mean_ESS = mean(ess), SD_ESS = sd(ess),
    P5_ESS = quantile(ess, .05), P95_ESS = quantile(ess, .95),
    Dw_mean = mean(D_w), Dw_sd = sd(D_w),
    eps_A_mean = mean(eps_A), eps_C_mean = mean(eps_C),
    .groups = "drop"
  )

cor_tbl <- ds_cors %>%
  mutate(abs_cor = abs(cor)) %>%
  group_by(ate_exp, mech, phi, weight, dgm, method, rep) %>%
  summarise(mean_abs_cor = mean(abs_cor), .groups = "drop") %>%
  group_by(ate_exp, mech, phi, weight, dgm, method) %>%
  summarise(
    Mean_rho = mean(mean_abs_cor), SD_rho = sd(mean_abs_cor),
    P95_rho = quantile(mean_abs_cor, .95), Max_rho = max(mean_abs_cor),
    .groups = "drop"
  )

balance <- inner_join(ess_tbl, cor_tbl,
  by = c("ate_exp", "mech", "phi", "weight", "dgm", "method"))
write_csv(balance, file.path(out_dir, "balance_summary.csv.gz"))

# Density curves for the bias plot violins ------------------------------------

dens <- ds_models %>%
  mutate(diff = estimate - log(ate_exp)) %>%
  filter(!is.na(diff)) %>%
  group_by(ate_exp, mech, phi, weight, dgm, method) %>%
  group_modify(function(d, key) {
    de <- density(d$diff, n = 96, adjust = 0.5, from = min(d$diff), to = max(d$diff))
    tibble(x = de$x, y = de$y)
  }) %>%
  ungroup()
write_csv(dens, file.path(out_dir, "bias_density.csv.gz"))

message("perf: ", nrow(perf), " rows, balance: ", nrow(balance),
        " rows, density: ", nrow(dens), " rows")

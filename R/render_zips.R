# Prerender the zip plots as images, one per scenario combination.
# Zip plots need every repetition, so they are drawn offline here and both
# the app and the static site show the matching image from docs/plots.

library(readr)
library(dplyr)
library(ggplot2)

root <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
raw_dir <- file.path(root, "data-raw")
out_dir <- file.path(root, "build", "zips")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ds_models <- read_csv(file.path(raw_dir, "models_small.csv.gz"), show_col_types = FALSE)

pretty_dgm <- function(x) dplyr::recode(
  as.character(x),
  nb_bin = "NegBin", pois_bin = "Poisson",
  .default = as.character(x)
)

method_order <- c("Unadjusted", "Adjusted", "Multinomial", "CBPS", "npCBPS", "GBM", "Energy")

plot_zip_with_estimates <- function(data, true_value) {
  data$dgm <- pretty_dgm(data$dgm)
  data$method <- factor(data$method, levels = intersect(method_order, unique(data$method)))

  data <- data %>%
    filter(!is.na(std.error) & std.error > 0) %>%
    mutate(
      z_score = (estimate - true_value) / std.error,
      abs_z_score = abs(z_score),
      includes_true_value =
        ifelse(conf.low <= true_value & conf.high >= true_value, "Yes", "No")
    ) %>%
    group_by(method) %>%
    mutate(centile = percent_rank(abs_z_score)) %>%
    ungroup()

  perc95 <- data %>%
    group_by(method) %>%
    summarise(p95 = quantile(centile, .95), .groups = "drop")

  ggplot(data, aes(x = estimate, y = centile)) +
    geom_errorbarh(aes(
      xmin = conf.low, xmax = conf.high,
      colour = includes_true_value
    ), height = 0.002) +
    geom_point(colour = "white", size = 0.4) +
    geom_vline(xintercept = true_value, colour = "red", linetype = "dashed") +
    scale_color_manual(values = c(Yes = "black", No = "orange")) +
    scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    labs(
      title = NULL,
      x = "Estimate", y = "Fractional centile of |Z-score|",
      colour = "CI includes\ntrue value"
    ) +
    theme_minimal() +
    facet_grid(dgm ~ method) +
    geom_hline(
      data = perc95, aes(yintercept = p95),
      colour = "blue", linetype = "dotted"
    ) +
    ylim(0.5, 1)
}

key_str <- function(x) gsub("\\.", "p", as.character(x))

scenarios <- ds_models %>% distinct(ate_exp, mech, phi, weight)
variants <- list(both = c("nb_bin", "pois_bin"), nb = "nb_bin", pois = "pois_bin")

for (i in seq_len(nrow(scenarios))) {
  sc <- scenarios[i, ]
  df_sc <- ds_models %>%
    filter(ate_exp == sc$ate_exp, mech == sc$mech, phi == sc$phi, weight == sc$weight)
  for (v in names(variants)) {
    df <- df_sc %>% filter(dgm %in% variants[[v]])
    g <- plot_zip_with_estimates(df, true_value = log(sc$ate_exp))
    ht <- if (v == "both") 8 else 4.5
    fname <- sprintf(
      "zip_%s_%s_%s_%s_%s.png",
      key_str(sc$ate_exp), sc$mech, key_str(sc$phi), sc$weight, v
    )
    ggsave(file.path(out_dir, fname), g, width = 12, height = ht, dpi = 200)
  }
  message("zip set ", i, " of ", nrow(scenarios))
}

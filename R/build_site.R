# Build the static site in docs. Writes the summary data as JSON, renders
# bias and coverage plots as svg for every scenario, copies the zip images
# and the static page sources. The live app is exported separately by
# make_app.R into docs/app.

library(readr)
library(dplyr)
library(ggplot2)
library(jsonlite)
library(svglite)

root <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
data_dir <- file.path(root, "app", "data")
docs <- file.path(root, "docs")
dir.create(file.path(docs, "data"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(docs, "plots"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(docs, "assets"), recursive = TRUE, showWarnings = FALSE)

perf <- read_csv(file.path(data_dir, "perf_summary.csv.gz"), show_col_types = FALSE)
balance <- read_csv(file.path(data_dir, "balance_summary.csv.gz"), show_col_types = FALSE)
bias_dens <- read_csv(file.path(data_dir, "bias_density.csv.gz"), show_col_types = FALSE)

# Summary data for the page ---------------------------------------------------

write_json(
  list(perf = perf, balance = balance),
  file.path(docs, "data", "summaries.json"),
  digits = 8, na = "null"
)

# Plot helpers, kept in sync with app/app.R -----------------------------------

pretty_dgm <- function(x) dplyr::recode(
  as.character(x),
  nb_bin = "NegBin", pois_bin = "Poisson",
  .default = as.character(x)
)

label_dgm_display <- function(x) {
  x <- as.character(x)
  out <- x
  out[x %in% c("nb_bin", "NegBin")] <- "DGM: Negative Binomial"
  out[x %in% c("pois_bin", "Poisson")] <- "DGM: Poisson"
  out
}

key_str <- function(x) gsub("\\.", "p", as.character(x))

# Method order used in the manuscript
method_order <- c("Unadjusted", "Adjusted", "Multinomial", "CBPS", "npCBPS", "GBM", "Energy")
order_methods <- function(x) factor(x, levels = intersect(method_order, unique(x)))

plot_coverage_by_method <- function(df, nominal = 0.95) {
  cov_summary <- df %>%
    mutate(
      dgm_lab = label_dgm_display(pretty_dgm(dgm)),
      coverage = cover_est,
      ci_lower = pmax(0, cover_est - qnorm(0.975) * cover_mcse),
      ci_upper = pmin(1, cover_est + qnorm(0.975) * cover_mcse)
    )
  cov_summary$method <- order_methods(cov_summary$method)

  y_min <- min(cov_summary$ci_lower, nominal, na.rm = TRUE)
  y_max <- max(cov_summary$ci_upper, nominal, na.rm = TRUE)
  pad <- 0.02
  lims <- c(max(0, y_min - pad), min(1, y_max + pad))
  brks <- seq(floor(lims[1] * 20) / 20, ceiling(lims[2] * 20) / 20, by = 0.05)

  ggplot(cov_summary, aes(x = method, y = coverage)) +
    geom_point(size = 2, colour = "black") +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0, colour = "black") +
    geom_hline(yintercept = nominal, linetype = "dashed", linewidth = 0.6) +
    scale_y_continuous(limits = lims, breaks = brks, minor_breaks = NULL,
                       expand = expansion(mult = c(0, 0))) +
    labs(title = NULL, x = "Method for Constructing Weights",
         y = "Coverage with Monte Carlo 95% CI") +
    facet_wrap(~ dgm_lab) +
    theme_bw(base_size = 14) +
    theme(
      legend.position = "none",
      strip.background = element_rect(fill = "white", colour = NA),
      strip.text = element_text(face = "bold", size = 15),
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 13, margin = margin(t = 6, r = 6)),
      panel.spacing.x = grid::unit(1.2, "lines")
    )
}

plot_bias_by_method <- function(dens_df, perf_df) {
  bias_summary <- perf_df %>%
    mutate(dgm_lab = label_dgm_display(pretty_dgm(dgm)), bias = bias_est) %>%
    select(method, dgm_lab, bias)
  lev <- rev(intersect(method_order, unique(bias_summary$method)))

  dens_df <- dens_df %>%
    mutate(dgm_lab = label_dgm_display(pretty_dgm(dgm)))

  half_width <- 0.55
  polys <- dens_df %>%
    group_by(method, dgm_lab) %>%
    group_modify(function(d, key) {
      w <- d$y / max(d$y) * half_width
      tibble(diff = c(d$x, rev(d$x)), off = c(w, rep(0, length(w))))
    }) %>%
    ungroup() %>%
    mutate(pos = as.numeric(factor(method, levels = lev)), ypos = pos + 0.06 + off)

  bias_summary <- bias_summary %>%
    mutate(pos = as.numeric(factor(method, levels = lev)))

  ggplot() +
    geom_polygon(
      data = polys,
      aes(x = diff, y = ypos, group = interaction(method, dgm_lab), fill = method),
      alpha = 0.9, colour = NA
    ) +
    geom_segment(data = bias_summary,
                 aes(x = 0, xend = bias, y = pos, yend = pos), colour = "black") +
    geom_point(data = bias_summary,
               aes(x = bias, y = pos), colour = "black", size = 1.2) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6) +
    scale_x_continuous(limits = c(-0.5, 0.5), breaks = seq(-0.5, 0.5, 0.1),
                       minor_breaks = NULL) +
    scale_y_continuous(breaks = seq_along(lev), labels = lev,
                       limits = c(0.5, length(lev) + 0.7)) +
    labs(
      title = NULL,
      y = "Method for Constructing Weights",
      x = expression("Bias on the Log Risk Ratio Scale and Distribution of" ~
                       hat(italic(theta)[i]) - italic(theta))
    ) +
    facet_wrap(~ dgm_lab) +
    theme_bw(base_size = 14) +
    theme(
      legend.position = "none",
      strip.background = element_rect(fill = "white", colour = NA),
      strip.text = element_text(face = "bold", size = 15),
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 13, margin = margin(t = 6, r = 6)),
      panel.grid = element_blank(),
      panel.spacing.x = grid::unit(1.2, "lines")
    )
}

# Render one bias and one coverage svg per scenario ---------------------------

scenarios <- perf %>% distinct(ate_exp, mech, phi, weight)
variants <- list(both = c("nb_bin", "pois_bin"), nb = "nb_bin", pois = "pois_bin")

for (i in seq_len(nrow(scenarios))) {
  sc <- scenarios[i, ]
  for (v in names(variants)) {
    key <- sprintf("%s_%s_%s_%s_%s",
                   key_str(sc$ate_exp), sc$mech, key_str(sc$phi), sc$weight, v)
    pf <- perf %>%
      filter(ate_exp == sc$ate_exp, mech == sc$mech, phi == sc$phi,
             weight == sc$weight, dgm %in% variants[[v]])
    dn <- bias_dens %>%
      filter(ate_exp == sc$ate_exp, mech == sc$mech, phi == sc$phi,
             weight == sc$weight, dgm %in% variants[[v]])
    wd_cov <- if (v == "both") 14 else 8
    wd_bias <- if (v == "both") 11 else 6.5
    ggsave(file.path(docs, "plots", paste0("cov_", key, ".svg")),
           plot_coverage_by_method(pf), width = wd_cov, height = 6.5)
    ggsave(file.path(docs, "plots", paste0("bias_", key, ".svg")),
           plot_bias_by_method(dn, pf), width = wd_bias, height = 7)
  }
}

# Copy zip images and the page sources ----------------------------------------

zips <- list.files(file.path(root, "build", "zips"), full.names = TRUE)
file.copy(zips, file.path(docs, "plots"), overwrite = TRUE)

# stamp asset urls so browsers fetch fresh files after each deploy
stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
stamp_copy <- function(from, to) {
  txt <- readLines(from, warn = FALSE)
  writeLines(gsub("__BUILD__", stamp, txt, fixed = TRUE), to)
}
stamp_copy(file.path(root, "site", "index.html"), file.path(docs, "index.html"))
writeLines(stamp, file.path(docs, "build.txt"))
stamp_copy(file.path(root, "site", "assets", "app.js"),
           file.path(docs, "assets", "app.js"))
file.copy(file.path(root, "site", "assets", "style.css"),
          file.path(docs, "assets"), overwrite = TRUE)

message("site built: ", length(list.files(file.path(docs, "plots"))), " plot files")

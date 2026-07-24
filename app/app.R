# Results explorer for the IPTW count exposure simulations.
# This version reads small precomputed summaries built by R/precompute.R,
# so nothing heavy is computed in the browser. Zip plots are prerendered
# images from R/render_zips.R, served from the plots folder next to the app.

library(shiny)
library(bslib)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(readr)
library(munsell)

# Data ------------------------------------------------------------------------

app_base <- if (dir.exists("data")) "." else "app"
data_dir <- file.path(app_base, "data")

perf <- read_csv(file.path(data_dir, "perf_summary.csv.gz"), show_col_types = FALSE)
balance <- read_csv(file.path(data_dir, "balance_summary.csv.gz"), show_col_types = FALSE)
bias_dens <- read_csv(file.path(data_dir, "bias_density.csv.gz"), show_col_types = FALSE)

sim_params <- perf %>%
  distinct(ate_exp, mech, phi, dgm, method, weight) %>%
  arrange(ate_exp, mech, phi)

# Helpers ---------------------------------------------------------------------

app_theme <- bs_theme(version = 5, preset = "bootstrap")

pretty_dgm <- function(x) dplyr::recode(
  as.character(x),
  nb_bin = "NegBin", pois_bin = "Poisson",
  NegBin = "NegBin", Poisson = "Poisson",
  .default = as.character(x)
)

label_dgm_display <- function(x) {
  x <- as.character(x)
  out <- x
  out[x %in% c("nb_bin", "NegBin")] <- "DGM: Negative Binomial"
  out[x %in% c("pois_bin", "Poisson")] <- "DGM: Poisson"
  out[is.na(x)] <- ""
  out
}

key_str <- function(x) gsub("\\.", "p", as.character(x))

# Method order used in the manuscript, applied to tables and plots
method_order <- c("Unadjusted", "Adjusted", "Multinomial", "CBPS", "npCBPS", "GBM", "Energy")
order_methods <- function(x) factor(x, levels = intersect(method_order, unique(x)))

format_perf_table <- function(df) {
  if (!nrow(df)) return(NULL)

  to_rel_bias <- function(est, se) {
    bad <- !is.finite(est) | !is.finite(se) | is.na(est) | is.na(se)
    out <- sprintf("%.1f%% (%.1f%%)", est * 100, se * 100)
    out[bad] <- "–"
    out
  }

  df %>%
    mutate(dgm = pretty_dgm(dgm)) %>%
    mutate(
      `Bias (MCSE)` = sprintf("%.3f (%.3f)", bias_est, bias_mcse),
      `Rel. Bias (MCSE)` = to_rel_bias(rbias_est, rbias_mcse),
      `Emp. SE` = sprintf("%.3f", empse_est),
      `Model SE` = sprintf("%.3f", modelse_est),
      `Coverage (MCSE)` = sprintf("%.3f (%.3f)", cover_est, cover_mcse)
    ) %>%
    mutate(bias_abs = abs(bias_est), rbias_abs = abs(rbias_est)) %>%
    select(
      Exposure = dgm, Method = method,
      `Bias (MCSE)`, `Rel. Bias (MCSE)`, `Emp. SE`, `Model SE`, `Coverage (MCSE)`,
      bias_abs, rbias_abs
    ) %>%
    arrange(Exposure, order_methods(Method))
}

format_balance_table <- function(df) {
  if (!nrow(df)) return(NULL)
  df %>%
    mutate(dgm = pretty_dgm(dgm)) %>%
    select(
      Exposure = dgm, Method = method,
      Mean_ESS, SD_ESS, P5_ESS, P95_ESS,
      Dw_mean, Dw_sd, eps_A_mean, eps_C_mean,
      Mean_rho, SD_rho, P95_rho, Max_rho
    ) %>%
    arrange(Exposure, order_methods(Method))
}

round_numeric_cols <- function(df) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  num_cols <- num_cols[!grepl("_abs$", num_cols)]
  for (cl in num_cols) {
    x <- df[[cl]]
    ch <- as.character(x)
    tiny <- abs(x) < 1e-4 & x != 0
    small <- abs(x) < 1e-3 & abs(x) >= 1e-4
    ch[tiny] <- "<0.0001"
    ch[small] <- "<0.001"
    keep <- !(tiny | small)
    if (any(keep)) {
      if (grepl("ESS", cl)) {
        ch[keep] <- format(round(x[keep]), scientific = FALSE, trim = TRUE)
      } else {
        rng <- range(x[keep])
        ch[keep] <- if (max(abs(rng)) < 1e3 && max(abs(rng)) > 1e-3) {
          sprintf("%.3f", round(x[keep], 3))
        } else {
          format(signif(x[keep], 3), scientific = TRUE)
        }
      }
    }
    df[[cl]] <- ch
  }
  df
}

prettify_headers <- function(df) {
  nm <- names(df)
  map <- c(
    Mean_ESS = "Mean ESS",
    SD_ESS = "SD ESS",
    P5_ESS = "5<sup>th</sup> perc ESS",
    P95_ESS = "95<sup>th</sup> perc ESS",
    Dw_mean = "Mean D<sub>w</sub>",
    Dw_sd = "SD D<sub>w</sub>",
    eps_A_mean = "Mean &epsilon;<sub>A</sub>",
    eps_C_mean = "Mean &epsilon;<sub>C</sub>",
    Mean_rho = "Mean |&rho;<sub>w</sub>|",
    SD_rho = "SD |&rho;<sub>w</sub>|",
    P95_rho = "95<sup>th</sup> |&rho;<sub>w</sub>|",
    Max_rho = "Max |&rho;<sub>w</sub>|"
  )
  names(df) <- ifelse(nm %in% names(map), map[nm], nm)
  df
}

# Coverage plot from the precomputed summaries
plot_coverage_by_method <- function(df, nominal = 0.95) {
  if (!nrow(df)) {
    return(ggplot() + labs(title = "No data.") + theme_void())
  }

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
  brk_start <- floor(lims[1] * 20) / 20
  brk_end <- ceiling(lims[2] * 20) / 20
  brks <- seq(brk_start, brk_end, by = 0.05)

  ggplot(cov_summary, aes(x = method, y = coverage)) +
    geom_point(size = 2, colour = "black") +
    geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0, colour = "black") +
    geom_hline(yintercept = nominal, linetype = "dashed", linewidth = 0.6) +
    scale_y_continuous(
      limits = lims, breaks = brks, minor_breaks = NULL,
      expand = expansion(mult = c(0, 0))
    ) +
    labs(
      title = NULL,
      x = "Method for Constructing Weights",
      y = "Coverage with Monte Carlo 95% CI"
    ) +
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

# Bias plot rebuilt from precomputed density curves. Violins are drawn as
# mirrored density polygons so the per repetition data are not needed.
plot_bias_by_method <- function(dens_df, perf_df) {
  if (!nrow(dens_df) || !nrow(perf_df)) {
    return(ggplot() + labs(title = "No data.") + theme_void())
  }

  bias_summary <- perf_df %>%
    mutate(
      dgm_lab = label_dgm_display(pretty_dgm(dgm)),
      bias = bias_est,
      ci_lower = bias_est - qnorm(0.975) * bias_mcse,
      ci_upper = bias_est + qnorm(0.975) * bias_mcse
    ) %>%
    select(method, dgm_lab, bias, ci_lower, ci_upper)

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
    geom_segment(
      data = bias_summary,
      aes(x = 0, xend = bias, y = pos, yend = pos),
      colour = "black"
    ) +
    geom_point(
      data = bias_summary,
      aes(x = bias, y = pos),
      colour = "black", size = 1.2
    ) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6) +
    scale_x_continuous(
      limits = c(-0.5, 0.5), breaks = seq(-0.5, 0.5, 0.1), minor_breaks = NULL
    ) +
    scale_y_continuous(
      breaks = seq_along(lev), labels = lev,
      limits = c(0.5, length(lev) + 0.7)
    ) +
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

# UI --------------------------------------------------------------------------

ui <- fluidPage(
  tags$head(
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Roboto:wght@400;700&display=swap"
    ),
    tags$style(HTML(":root{--bs-body-font-family:'Roboto',system-ui,sans-serif;}")),
    tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/jspdf/2.5.1/jspdf.umd.min.js"),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('download-csv', function(msg) {
        var blob = new Blob([msg.data], { type: 'text/csv;charset=utf-8;' });
        var a = document.createElement('a');
        var url = URL.createObjectURL(blob);
        a.href = url; a.download = msg.filename;
        document.body.appendChild(a); a.click();
        document.body.removeChild(a); URL.revokeObjectURL(url);
      });
      Shiny.addCustomMessageHandler('download-pdf', function(msg) {
        const { jsPDF } = window.jspdf;
        function findVisiblePlotImage(ids) {
          for (const id of ids) {
            var container = document.getElementById(id);
            if (!container) continue;
            var img = container.getElementsByTagName('img')[0];
            if (!img) continue;
            if (container.offsetParent !== null &&
                window.getComputedStyle(container).display !== 'none' &&
                window.getComputedStyle(container).visibility !== 'hidden') {
              return img;
            }
          }
          return null;
        }
        var img = findVisiblePlotImage(['bias_plot','coverage_plot','zip_img']);
        if (!img) { alert('Plot image not found'); return; }
        var doc = new jsPDF();
        doc.addImage(img.src, 'PNG', 10, 10, 190, 0);
        doc.save(msg.filename);
      });
    "))
  ),

  theme = app_theme,

  tags$style(HTML("
  div.dataTables_filter{ float:left!important; text-align:left!important; }
  table.dataTable tbody td{ padding:6px 10px; }
  table.dataTable thead th{
    text-align:center;
    vertical-align:bottom;
    padding:6px 16px 4px 16px;
    white-space:nowrap;
  }
")),

  titlePanel("Simulation Results for IPW of Count Exposures"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      h4("Simulation Parameters"),
      selectInput("ate_exp", "Effect Size (ATE):", choices = NULL),
      uiOutput("mech_ui"),
      uiOutput("phi_ui"),
      selectInput(
        "weight_type", "Winsorise at 99th perc:",
        choices = c("No" = "raw", "Yes" = "win"), selected = "raw"
      ),
      checkboxGroupInput("dgm", "Exposure Distribution:", choices = NULL),

      hr(),
      h4("View Selection"),
      selectInput(
        "view_type", "Result Type to View:",
        choices = c("Model Performance" = "models",
                    "Covariate Balance" = "balance")
      ),

      hr(),
      uiOutput("method_ui"),

      hr(),
      h4("Downloads"),
      actionButton("btn_dl_csv", "Download table (.csv)",
                   style = "width:100%; margin-bottom:5px;"),
      actionButton("btn_dl_pdf", "Download plot (.pdf)",
                   style = "width:100%;")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("Summary Table", DTOutput("summary_tbl")),
        tabPanel("Bias Plot", plotOutput("bias_plot", height = "800px")),
        tabPanel("Coverage Plot", plotOutput("coverage_plot", height = "800px")),
        tabPanel("Zip Plot", uiOutput("zip_ui"))
      )
    )
  )
)

# Server ----------------------------------------------------------------------

server <- function(input, output, session) {
  updateSelectInput(
    session, "ate_exp",
    choices = setNames(sort(unique(sim_params$ate_exp)),
                       paste0("ln ", sort(unique(sim_params$ate_exp)))),
    selected = 1.1
  )
  updateCheckboxGroupInput(
    session, "dgm",
    choices = setNames(unique(sim_params$dgm), pretty_dgm(unique(sim_params$dgm))),
    selected = "nb_bin"
  )

  output$mech_ui <- renderUI({
    req(input$ate_exp)
    if (isTRUE(as.numeric(input$ate_exp) == 1.1)) {
      selectInput("mech", "Missingness Mechanism:", choices = unique(sim_params$mech))
    } else {
      NULL
    }
  })

  output$phi_ui <- renderUI({
    req(input$ate_exp)
    if (!isTRUE(as.numeric(input$ate_exp) == 1.1)) return(NULL)
    req(input$mech)
    if (input$mech == "complete") {
      selectInput("phi", "Proportion of Missingness:", choices = 0, selected = 0)
    } else {
      selectInput(
        "phi", "Proportion of Missingness:",
        choices = sort(unique(sim_params$phi[sim_params$mech == input$mech]))
      )
    }
  })

  output$method_ui <- renderUI({
    req(input$view_type)
    available <- if (input$view_type == "models") {
      unique(sim_params$method)
    } else {
      setdiff(unique(sim_params$method), c("Unadjusted", "Adjusted"))
    }
    available_sorted <- intersect(method_order, available)
    checkboxGroupInput("method", "Method:", choices = available_sorted, selected = available_sorted)
  })

  mech_value <- reactive({
    if (isTRUE(as.numeric(input$ate_exp) == 1.1)) req(input$mech) else "complete"
  })
  phi_value <- reactive({
    if (!isTRUE(as.numeric(input$ate_exp) == 1.1)) {
      0
    } else {
      req(input$mech)
      if (input$mech == "complete") 0 else req(input$phi)
    }
  })

  base_filter <- function(ds) {
    ds %>% filter(
      ate_exp == input$ate_exp,
      mech == mech_value(),
      phi == phi_value(),
      weight == input$weight_type,
      dgm %in% input$dgm,
      method %in% input$method
    )
  }
  filt_perf <- reactive(base_filter(perf))
  filt_balance <- reactive(base_filter(balance))
  filt_dens <- reactive(base_filter(bias_dens))

  ## Summary table
  current_table_raw <- reactive({
    if (input$view_type == "models") {
      format_perf_table(filt_perf())
    } else {
      format_balance_table(filt_balance())
    }
  })

  current_table_disp <- reactive({
    tbl <- current_table_raw()
    if (is.null(tbl)) return(NULL)
    tbl <- round_numeric_cols(tbl)
    if (input$view_type == "models" && isTRUE(as.numeric(input$ate_exp) == 1.0)) {
      names(tbl)[names(tbl) == "Rel. Bias (MCSE)"] <- "Rel. Bias (MCSE)<sup>†</sup>"
    }
    if (input$view_type == "balance") tbl <- prettify_headers(tbl)
    tbl
  })

  output$summary_tbl <- renderDT({
    tbl <- current_table_disp()
    if (is.null(tbl)) {
      datatable(
        data.frame(Message = "No data for this combination."),
        class = "compact", rownames = FALSE
      )
    } else {
      footnote <- if (input$view_type == "models") {
        base_ft <- paste(
          "Entries are Monte Carlo summaries over 2,000 simulated datasets.",
          "Point estimates and confidence intervals were derived from weighted",
          "Poisson regression models with a sandwich estimator for variance.",
          "Unweighted outcome regressions (adjusted and unadjusted) are shown",
          "for comparison. All IPTW methods used stabilised weights.<br />(np)CBPS &ndash;",
          "(Non-Parametric) Covariate Balancing Propensity Scores; Emp. SE &ndash;",
          "Empirical Standard Error; GBM &ndash; Generalised Boosted Models;",
          "MCSE &ndash; Monte Carlo Standard Error; Model SE &ndash; Model-Based",
          "Standard Error; Rel. Bias &ndash; Relative Bias.",
          collapse = " "
        )
        if (isTRUE(as.numeric(input$ate_exp) == 1.0)) {
          paste0(
            base_ft,
            "<br /><span style='font-style:italic'>† Relative bias is undefined when the true value is zero (RR = 1.0), so cells show a dash.</span>"
          )
        } else {
          base_ft
        }
      } else {
        paste(
          "The &epsilon;<sub>C</sub> metric and the absolute treatment&ndash;covariate",
          "correlations were averaged across the three confounders.<br />(np)CBPS &ndash;",
          "(Non-Parametric) Covariate Balancing Propensity Scores; Dw &ndash;",
          "distance metric optimised by the energy-balancing approach;",
          "&epsilon;<sub>A</sub> &ndash; energy distance between the weighted and",
          "unweighted marginal distributions of the exposure; &epsilon;<sub>C</sub>",
          "&ndash; energy distance between the weighted and unweighted marginal",
          "distributions of the covariates; ESS &ndash; Effective Sample Size;",
          "GBM &ndash; Generalised Boosted Models; &rho;<sub>w</sub> &ndash; average",
          "weighted treatment&ndash;covariate correlation; perc &ndash; percentile;",
          "SD &ndash; standard deviation.",
          collapse = " "
        )
      }

      ncols <- ncol(tbl)
      all_idx0 <- 0:(ncols - 1)
      left_keep <- which(colnames(tbl) %in% c("Exposure", "Method"))
      centre_targets <- setdiff(all_idx0, left_keep - 1)
      opts <- list(
        scrollX = TRUE,
        pageLength = 20,
        autoWidth = TRUE,
        fixedColumns = list(leftColumns = if (input$view_type == "balance") 2 else 1)
      )
      col_defs <- list()
      if (length(centre_targets)) {
        col_defs <- c(col_defs, list(list(className = "dt-center", targets = centre_targets)))
      }
      abs_idx <- which(grepl("_abs$", colnames(tbl))) - 1
      if (length(abs_idx)) {
        bias_idx <- which(colnames(tbl) %in% c("Bias (MCSE)")) - 1
        rbias_idx <- which(grepl("^Rel. Bias", colnames(tbl))) - 1
        col_defs <- c(col_defs, list(
          list(visible = FALSE, targets = abs_idx),
          list(orderData = abs_idx[1], targets = bias_idx),
          list(orderData = abs_idx[2], targets = rbias_idx)
        ))
      }
      if (length(col_defs)) opts$columnDefs <- col_defs
      if (input$view_type == "models") {
        opts$headerCallback <- DT::JS("
          function(thead, data, start, end, display) {
            var $ths = $(thead).find('th');
            if ($ths.length >= 2) {
              $ths.eq(0).css('text-align', 'left');
              $ths.eq(1).css('text-align', 'left');
            }
          }
        ")
      }

      datatable(
        tbl,
        class = "stripe hover compact order-column row-border",
        rownames = FALSE,
        filter = "top",
        extensions = c("FixedColumns"),
        options = opts,
        selection = "none",
        escape = FALSE,
        caption = tags$caption(
          style = "caption-side: bottom; text-align: left; font-size: 0.85em;",
          HTML(footnote)
        )
      )
    }
  })

  ## Zip plot, prerendered image
  output$zip_ui <- renderUI({
    req(input$view_type == "models")
    validate(need(length(input$dgm) > 0, "Select at least one exposure distribution."))
    variant <- if (length(input$dgm) == 2) {
      "both"
    } else if (input$dgm == "nb_bin") {
      "nb"
    } else {
      "pois"
    }
    fname <- sprintf(
      "zip_%s_%s_%s_%s_%s.png",
      key_str(input$ate_exp), mech_value(), key_str(phi_value()), input$weight_type, variant
    )
    div(id = "zip_img",
        tags$img(src = file.path("..", "plots", fname), style = "width:100%; height:auto;"))
  })

  ## Coverage plot
  output$coverage_plot <- renderPlot({
    req(input$view_type == "models")
    df <- filt_perf()
    g <- plot_coverage_by_method(df)
    print(g)
  })

  ## Bias plot
  output$bias_plot <- renderPlot({
    req(input$view_type == "models")
    g <- plot_bias_by_method(filt_dens(), filt_perf())
    print(g)
  })

  observe({
    if (input$view_type != "models") {
      hideTab("main_tabs", "Bias Plot")
      hideTab("main_tabs", "Coverage Plot")
      hideTab("main_tabs", "Zip Plot")
    } else {
      showTab("main_tabs", "Bias Plot")
      showTab("main_tabs", "Coverage Plot")
      showTab("main_tabs", "Zip Plot")
    }
  })

  ## Table download as CSV
  observeEvent(input$btn_dl_csv, {
    tbl <- current_table_disp()
    validate(need(!is.null(tbl), "No data to download"))

    clean_headers <- function(x) {
      x <- gsub("<[^>]+>", "", x)
      x <- gsub("&epsilon;", "epsilon", x, fixed = TRUE)
      x <- gsub("&rho;", "rho", x, fixed = TRUE)
      x <- gsub(" ", " ", x, fixed = TRUE)
      x <- gsub("epsilon([AC])", "epsilon_\\L\\1", x, perl = TRUE)
      x <- gsub("rho([w])", "rho_\\1", x, perl = TRUE)
      x <- gsub("([0-9])<sup>th</sup>", "\\1th", x)
      x
    }
    tbl <- tbl[, !grepl("_abs$", colnames(tbl)), drop = FALSE]
    coln <- clean_headers(colnames(tbl))

    tbl_csv <- tbl
    tbl_csv[] <- lapply(tbl_csv, function(col) {
      if (is.character(col)) gsub("&ndash;", "–", col, fixed = TRUE) else col
    })

    csv_lines <- c(
      paste(coln, collapse = ","),
      apply(tbl_csv, 1, function(r) paste(r, collapse = ","))
    )
    csv_text <- paste(csv_lines, collapse = "\r\n")
    session$sendCustomMessage(
      "download-csv",
      list(data = csv_text, filename = paste0("summary-", Sys.Date(), ".csv"))
    )
  })

  ## Plot download as PDF
  observeEvent(input$btn_dl_pdf, {
    session$sendCustomMessage(
      "download-pdf",
      list(filename = paste0("plot-", Sys.Date(), ".pdf"))
    )
  })
}

shinyApp(ui, server)

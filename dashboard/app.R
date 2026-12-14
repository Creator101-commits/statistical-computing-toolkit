library(shiny)

results_dir <- Sys.getenv("STATCRAFT_RESULTS", "../results")

read_result <- function(name) {
  path <- file.path(results_dir, name)
  if (!file.exists(path)) return(NULL)
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}

evidence <- list(
  calibration = read_result("calibration.csv"),
  survival = read_result("survival.csv"),
  groups = read_result("groups.csv"),
  pooling = read_result("pooling.csv")
)

palette <- c(ink = "#163348", teal = "#087F75", rust = "#BB4929",
             paper = "#F5F1E8", muted = "#667A82", rule = "#D4DCD7")

ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1"),
    tags$title("Statcraft"),
    tags$style(HTML("
      :root {
        color-scheme: light;
        --paper: #f5f1e8;
        --ink: #163348;
        --teal: #087f75;
        --rust: #bb4929;
        --muted: #536a73;
        --rule: #d4dcd7;
      }
      html { background: var(--paper); font-size: 16px; }
      body {
        background: var(--paper);
        color: var(--ink);
        font-family: 'Helvetica Neue', Helvetica, Arial, 'DejaVu Sans', sans-serif;
        font-size: 16px;
        line-height: 1.55;
      }
      ::selection { background: #b8d8cf; color: var(--ink); }
      a { color: var(--teal); text-underline-offset: .18em; }
      a:focus-visible, button:focus-visible, select:focus-visible {
        outline: 3px solid var(--rust);
        outline-offset: 3px;
      }
      .statcraft-shell { max-width: 1180px; margin: 0 auto; padding: 3.2rem 2rem 2.5rem; }
      .masthead { border-bottom: 1px solid var(--rule); padding-bottom: 1.7rem; }
      h1 {
        color: var(--ink);
        font-family: Georgia, 'Times New Roman', serif;
        font-size: 3.1rem;
        font-weight: 400;
        letter-spacing: -.025em;
        line-height: 1.05;
        margin: 0 0 .7rem;
      }
      .deck { color: var(--muted); font-size: 1.08rem; max-width: 68ch; margin: 0; }
      .controls {
        align-items: end;
        display: grid;
        gap: 1.3rem;
        grid-template-columns: minmax(220px, 1.2fr) minmax(150px, .55fr);
        max-width: 680px;
        padding: 1.6rem 0 1.2rem;
      }
      .control-label { color: var(--ink); font-size: .82rem; font-weight: 700; letter-spacing: .04em; }
      .shiny-input-container:not(.shiny-input-container-inline) { width: 100%; }
      .form-control {
        background: #fffdf8;
        border: 1px solid #91a5a1;
        border-radius: 3px;
        box-shadow: none;
        color: var(--ink);
        height: 2.9rem;
        margin-top: .35rem;
      }
      .chart-wrap {
        background: #fffdf8;
        border: 1px solid var(--rule);
        padding: .75rem .9rem .2rem;
      }
      .reading {
        border-top: 1px solid var(--rule);
        color: var(--muted);
        font-size: .96rem;
        margin-top: 1.15rem;
        max-width: 74ch;
        padding-top: .9rem;
      }
      .download-row { padding-top: .8rem; }
      .btn-default {
        background: var(--ink);
        border: 1px solid var(--ink);
        border-radius: 3px;
        color: #fffdf8;
        font-weight: 600;
        padding: .65rem 1rem;
      }
      .btn-default:hover, .btn-default:focus {
        background: var(--teal);
        border-color: var(--teal);
        color: white;
      }
      .footnote { color: var(--muted); font-size: .82rem; margin-top: 2.4rem; }
      .shiny-output-error { color: #8c321d; }
      @media (max-width: 640px) {
        .statcraft-shell { padding: 2rem 1rem 1.5rem; }
        h1 { font-size: 2.45rem; }
        .controls { grid-template-columns: 1fr; gap: .6rem; padding-top: 1.2rem; }
        .control-label { text-align: left; }
        .chart-wrap { margin: 0 -.25rem; padding: .25rem; }
        .chart-wrap .shiny-plot-output { height: 430px !important; }
        .download-row { padding-top: 1rem; }
      }
      @media (prefers-reduced-motion: reduce) {
        *, *::before, *::after { scroll-behavior: auto !important; transition-duration: .01ms !important; }
      }
    "))
  ),
  div(
    class = "statcraft-shell",
    tags$header(
      class = "masthead",
      h1("Statcraft"),
      p(class = "deck",
        "Explore power, coverage, survival and shrinkage from saved studies.")
    ),
    div(
      class = "controls",
      div(
        class = "control-label",
        selectInput(
          "study", "Study",
          choices = c("Power" = "power", "Coverage" = "coverage",
                      "Survival" = "survival", "Shrinkage" = "shrinkage"),
          selectize = FALSE
        )
      ),
      conditionalPanel(
        "input.study === 'power' || input.study === 'coverage'",
        div(
          class = "control-label",
          selectInput("size", "Sample size", choices = c(24, 96),
                      selectize = FALSE)
        )
      )
    ),
    tags$main(
      class = "chart-wrap",
      plotOutput("chart", height = "560px", width = "100%")
    ),
    div(class = "reading", textOutput("reading")),
    div(class = "download-row", downloadButton("download", "Download data")),
    p(class = "footnote",
      "Plots read the published CSVs only. Synthetic studies are labeled; the survival curve uses NCCTG lung follow-up.")
  )
)

selected_rows <- function(study, size) {
  n <- as.numeric(size)
  if (study %in% c("power", "coverage")) {
    data <- evidence$calibration
    if (is.null(data)) return(NULL)
    keep <- data$n == n & data$ratio == 1 & data$missing == "none"
    if (study == "power") {
      keep <- keep & data$family == "normal" & data$method == "welch"
    } else {
      keep <- keep & data$delta == 0
    }
    return(data[keep, , drop = FALSE])
  }
  if (study == "survival") return(evidence$survival)
  if (study == "shrinkage") return(evidence$groups)
  NULL
}

server <- function(input, output, session) {
  current_data <- reactive(selected_rows(input$study, input$size))

  output$chart <- renderPlot({
    output_width <- session$clientData$output_chart_width
    small <- !is.null(output_width) && is.finite(output_width) &&
      output_width < 500
    data <- current_data()
    validate(need(!is.null(data), paste(
      "Published results are unavailable in", normalizePath(results_dir,
        mustWork = FALSE)
    )))
    validate(need(nrow(data) > 0, "No published rows match this selection."))
    par(
      bg = "#fffdf8", fg = palette[["ink"]], col.axis = palette[["muted"]],
      col.lab = palette[["ink"]], family = "sans",
      cex = if (small) .82 else 1,
      mar = if (small) c(4.5, 4.2, 2.8, 1) else
        c(5.4, 5.1, 3.2, 1.2),
      mgp = c(3, .8, 0), tcl = -.25
    )

    if (input$study == "power") {
      data <- data[order(data$delta), , drop = FALSE]
      plot(
        data$delta, data$rejection, type = "n", ylim = c(0, 1),
        xlab = if (small) "Mean shift" else "Mean difference (delta)",
        ylab = "Rejection probability",
        main = if (small) paste("Power, n =", input$size) else
          paste("Welch power at", input$size, "per arm"),
        cex.main = 1.15, font.main = 1
      )
      abline(h = seq(0, 1, by = .1), col = palette[["rule"]], lwd = .55)
      abline(h = .05, col = palette[["rule"]], lty = 2)
      segments(data$delta, data$rejection_lo, data$delta,
               data$rejection_hi, col = palette[["teal"]], lwd = 1.2)
      lines(data$delta, data$rejection, type = "b",
            col = palette[["teal"]], lwd = 2, pch = 19)
      valid_analytic <- is.finite(data$equal_variance_power)
      lines(data$delta[valid_analytic],
            data$equal_variance_power[valid_analytic],
            col = palette[["ink"]], lwd = 2, lty = 2)
      legend(
        "bottomright",
        legend = if (small) c("Welch, 95% CI", "Equal variance") else
          c("Empirical rejection (Wilson 95% interval)",
            "Equal-variance noncentral-t power"),
        col = c(palette[["teal"]], palette[["ink"]]),
        lty = c(1, 2), pch = c(19, NA), bty = "n",
        cex = if (small) .78 else .86
      )
    } else if (input$study == "coverage") {
      labels <- paste(data$family, data$method, sep = " / ")
      if (small) {
        labels <- paste(substr(data$family, 1, 3),
                        substr(data$method, 1, 3), sep = "/")
      }
      positions <- seq_len(nrow(data))
      par(mar = c(4, if (small) 5.8 else 8, 2.5, 1))
      plot(
        data$coverage, positions,
        xlim = c(min(.8, min(data$coverage_lo) - .01), 1),
        ylim = c(.5, nrow(data) + .5), yaxt = "n", ylab = "",
        xlab = "Empirical coverage",
        main = paste("Coverage at n =", input$size),
        type = "n", cex.main = 1.1, font.main = 1
      )
      axis(2, at = positions, labels = labels, las = 1,
           cex.axis = if (small) .64 else .72)
      abline(v = seq(.8, 1, by = .025), col = palette[["rule"]], lwd = .55)
      abline(v = .95, lty = 2, col = palette[["ink"]])
      segments(data$coverage_lo, positions, data$coverage_hi, positions,
               col = palette[["teal"]], lwd = 2)
      points(data$coverage, positions, pch = 19, col = palette[["rust"]])
    } else if (input$study == "survival") {
      data <- data[order(data$time), , drop = FALSE]
      plot(
        c(0, data$time), c(1, data$survival), type = "s",
        ylim = c(0, 1), xlab = "Follow-up time (days)",
        ylab = "Estimated survival",
        main = if (small) "Lung survival" else
          "NCCTG lung: status 2 is death",
        col = palette[["teal"]], lwd = 2.5, cex.main = 1.15,
        font.main = 1
      )
      abline(h = seq(0, 1, by = .1), col = palette[["rule"]], lwd = .55)
      lines(c(0, data$time), c(1, data$survival),
            type = "s", col = palette[["teal"]], lwd = 2.5)
      abline(h = .5, col = palette[["rule"]], lty = 2)
      mtext(if (small) "Kaplan-Meier" else
              "Kaplan-Meier product-limit estimate",
            side = 3, line = .25,
            adj = 0, cex = .82, col = palette[["muted"]])
    } else {
      xlim <- range(c(data$train, data$partial, data$theta), na.rm = TRUE)
      plot(
        data$train, data$partial, type = "n", xlim = xlim, ylim = xlim,
        xlab = "Unpooled training estimate",
        ylab = "Partial-pooling estimate",
        main = "Estimates by group",
        cex.main = 1.12, font.main = 1
      )
      grid(col = palette[["rule"]], lty = 1)
      abline(0, 1, col = palette[["rule"]], lty = 2, lwd = 1.4)
      group_sizes <- sort(unique(data$n))
      group_colors <- setNames(
        grDevices::colorRampPalette(
          c(palette[["teal"]], palette[["rust"]], palette[["ink"]])
        )(length(group_sizes)),
        as.character(group_sizes)
      )
      points(data$train, data$partial,
             pch = 21, bg = group_colors[as.character(data$n)],
             col = palette[["ink"]], cex = .8)
      legend(
        "topleft", legend = paste("Group n =", group_sizes),
        pt.bg = group_colors[as.character(group_sizes)], pch = 21,
        col = palette[["ink"]], bty = "n", cex = .84
      )
      if (!small && !is.null(evidence$pooling) &&
          all(c("method", "rmse") %in% names(evidence$pooling))) {
        summary <- paste(
          sprintf("%s RMSE %.2f", evidence$pooling$method,
                  evidence$pooling$rmse),
          collapse = "   ·   "
        )
        mtext(summary, side = 3, line = .25, adj = 0,
              cex = .78, col = palette[["muted"]])
      }
    }
  }, res = 110)

  output$reading <- renderText({
    if (input$study == "power") {
      sprintf(
        "Synthetic balanced normal samples, selected n=%s per arm. Welch empirical rejection is shown with Wilson 95%% intervals against analytical equal-variance t power.",
        input$size
      )
    } else if (input$study == "coverage") {
      sprintf(
        "Synthetic balanced, no-missingness, zero-effect samples at selected n=%s per arm. Welch targets a two-arm difference; bootstrap intervals target one sample mean.",
        input$size
      )
    } else if (input$study == "survival") {
      "Observed NCCTG lung follow-up from survival::lung; status 2 denotes death and other statuses are censored. The displayed curve is Kaplan–Meier."
    } else {
      "Synthetic group draws compare unpooled training estimates with partial-pooling estimates. Their group sample sizes are 2, 5, and 20; the 24/96 selector applies to the simulation studies."
    }
  })

  output$download <- downloadHandler(
    filename = function() paste0("statcraft-", input$study, ".csv"),
    content = function(file) {
      data <- current_data()
      if (is.null(data)) stop("Published result data is unavailable.")
      write.csv(data, file, row.names = FALSE, na = "")
    }
  )
}

shinyApp(ui, server)

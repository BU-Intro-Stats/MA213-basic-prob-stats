# =============================================================================
# Lecture 28 — Low Power: Power and Magnitude Errors (one screen)
#
# What happens when the effect size is very small? Power collapses, and the few
# significant results that do appear tend to be exaggerated (magnitude / Type M error).
#
# Power, β and exaggeration numbers are hidden until the "Show numbers" button
# (above the critical-regions graph) is switched on, so they can be used as
# worksheet answers.
#
# Run:   shiny::runApp("Lecture28_ShinyAppV2.R")   (or "Run App" in RStudio)
# Needs: shiny, bslib, plotly
#
# Model: two-sided (or one-sided) z-test of a difference.
#        Z = (estimate - null) / SE
#        Under H0:  Z ~ N(0, 1)
#        Under HA:  Z ~ N(lambda, 1),  lambda = (alt - null) / SE
#        Power  = P(reject H0 | HA)
#        Type M = E(|estimate - null| | reject) / |alt - null|   (exaggeration ratio)
#
# Three input modes (alpha and one- vs two-tailed are shared):
#   * Standardized:  n per group, sigma = 1, null = 0, effect size d  (SE = sqrt(2/n))
#   * Raw units:     one sigma, one n per group, null and alternative mean difference
#                    (SE = sigma * sqrt(2/n))
#   * Known SE:      standard error, study sample size N, null and alternative value.
#                    Used for the beauty & sex-ratio case study (SE = 3.3 percentage
#                    points, N = 2972, realistic effect = 1). The power curve assumes the
#                    same design at a different total N, i.e. SE scales as 1/sqrt(N).
#   A one-tailed test rejects in the direction of the alternative.
# =============================================================================

for (pkg in c("shiny", "bslib", "plotly")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

COL_NULL  <- "steelblue"
COL_ALT   <- "darkgreen"
COL_POWER <- "#2CA25F"
COL_BETA  <- "#F4A261"
COL_ALPHA <- "#D62828"
COL_MAG   <- "#495057"

# Beauty & sex-ratio case study (Gelman & Carlin, 2014)
CASE <- list(se = 3.3, N = 2972, null = 0, alt = 1, alpha = 0.05)

# ---- Calculations -----------------------------------------------------------
zcrit <- function(alpha, tails) if (tails == 2) qnorm(1 - alpha / 2) else qnorm(1 - alpha)

# SE at sample size n is k / sqrt(n); `s` is the state list built in the server
power_at <- function(delta, n, s) {
  lam <- delta / (s$k / sqrt(n))
  z   <- s$z
  if (s$tails == 2) pnorm(-z, lam) + pnorm(z, lam, lower.tail = FALSE)
  else if (s$side > 0) pnorm(z, lam, lower.tail = FALSE)
  else                 pnorm(-z, lam)
}

# Smallest n reaching `target` power (NA if no effect or beyond 10 million)
n_for_power <- function(target, delta, s) {
  if (delta == 0) return(NA_real_)
  f <- function(n) power_at(delta, n, s) - target
  if (f(2) >= 0) return(2)
  tryCatch(ceiling(uniroot(f, c(2, 1e7))$root), error = function(e) NA_real_)
}

# Magnitude (Type M) error / exaggeration ratio on the Z scale, Z ~ N(lam, 1).
# Rejection tails are Z < -z (if `lo_on`) and Z > z (if `hi_on`).
exaggeration <- function(lam, z, lo_on, hi_on) {
  if (lam == 0) return(NA_real_)
  up <- if (hi_on) pnorm(z, lam, lower.tail = FALSE) else 0
  dn <- if (lo_on) pnorm(-z, lam) else 0
  # E[|Z|; Z > z] = lam*up + phi(z - lam);  E[|Z|; Z < -z] = phi(-z - lam) - lam*dn
  e_abs <- (if (hi_on) lam * up + dnorm(z - lam) else 0) +
           (if (lo_on) dnorm(-z - lam) - lam * dn else 0)
  e_abs / (up + dn) / abs(lam)
}

fmt_n <- function(n) format(as.integer(n), big.mark = ",", scientific = FALSE)

# ---- UI ---------------------------------------------------------------------
# Layers of the critical-regions chart that can be shown / hidden
LAYERS <- list(
  null    = list(label = "H₀ curve",               col = COL_NULL),
  alt     = list(label = "Hₐ curve",               col = COL_ALT),
  reject  = list(label = "Rejection region",       col = "#333333"),
  alpha   = list(label = "α (Type I error)",       col = COL_ALPHA),
  beta    = list(label = "β (Type II error)",      col = "#C9731E"),
  power   = list(label = "Power (1 − β)",          col = COL_POWER),
  numbers = list(label = "Show numbers (power, β, …)", col = "#6C757D")
)

# A row of on/off toggle buttons that behaves like checkboxGroupInput(id)
toggle_buttons <- function(id, layers, selected = names(layers)) {
  btns <- lapply(names(layers), function(v) {
    L <- layers[[v]]; bid <- paste0(id, "_", v)
    tagList(
      tags$input(type = "checkbox", class = "btn-check", name = id, id = bid, value = v,
                 autocomplete = "off", checked = if (v %in% selected) NA),
      tags$label(class = "btn btn-sm", `for` = bid, L$label,
                 style = sprintf(paste0("--bs-btn-color:%1$s; --bs-btn-border-color:%1$s;",
                                        "--bs-btn-hover-color:#fff; --bs-btn-hover-bg:%1$s; --bs-btn-hover-border-color:%1$s;",
                                        "--bs-btn-active-color:#fff; --bs-btn-active-bg:%1$s; --bs-btn-active-border-color:%1$s;"),
                                 L$col))
    )
  })
  div(class = "d-flex flex-wrap align-items-center gap-1",
      span(class = "small text-muted me-1", "Show:"),
      div(id = id, class = "shiny-input-checkboxgroup d-flex flex-wrap gap-1", btns),
      actionButton(paste0(id, "_all"),  "All",  class = "btn-sm btn-link px-1"),
      actionButton(paste0(id, "_none"), "None", class = "btn-sm btn-link px-1"))
}

stat_tile <- function(title, id, sub_id, bg, fg = "white") {
  value_box(title, textOutput(id), textOutput(sub_id), max_height = "120px",
            theme = value_box_theme(bg = bg, fg = fg))
}

ui <- page_fillable(
  title = "Low Power Visualizer",
  theme = bs_theme(version = 5, primary = COL_NULL, font_scale = 0.85),
  padding = 16, gap = 12,

  div(
    h3(class = "mb-0", "What if the effect size is very low?"),
    p(class = "text-muted mb-0",
      "Shrink the effect size and watch power collapse. When power is low, the significant results that do",
      "appear are exaggerated (magnitude error).")
  ),

  # Controls ------------------------------------------------------------------
  card(
    fill = FALSE,
    card_body(
      div(class = "d-flex flex-wrap align-items-center gap-3",
          radioButtons("mode", NULL, inline = TRUE,
                       choices = c("Standardized (effect size, σ = 1)" = "std",
                                   "Raw units (σ, n)" = "raw",
                                   "Known standard error" = "se"),
                       selected = "std"),
          actionButton("case_study", "Load case study: beauty & sex ratios",
                       class = "btn-sm btn-outline-primary mb-3")),
      layout_columns(
        col_widths = c(8, 4),
        div(
          conditionalPanel(
            "input.mode == 'std'",
            layout_columns(
              col_widths = c(6, 6),
              sliderInput("n", "Sample size per group (n)", min = 5, max = 300, value = 50, step = 1,
                          width = "100%", animate = animationOptions(interval = 120)),
              sliderInput("d", "Effect size", min = 0, max = 1.5, value = 0.5, step = 0.01,
                          width = "100%", animate = animationOptions(interval = 200))
            )
          ),
          conditionalPanel(
            "input.mode == 'raw'",
            layout_columns(
              col_widths = rep(3, 4),
              numericInput("n_raw", "n (per group)", value = 30, min = 2, step = 1),
              numericInput("sd", "σ (common SD)", value = 10, min = 0.1),
              numericInput("null_mean", "H₀: μ₁ − μ₂", value = 0),
              numericInput("alt_mean", "Hₐ: μ₁ − μ₂", value = 5)
            )
          ),
          conditionalPanel(
            "input.mode == 'se'",
            layout_columns(
              col_widths = rep(3, 4),
              numericInput("se_in", "Standard error (SE)", value = CASE$se, min = 0.001, step = 0.1),
              numericInput("N_in", "Study sample size (N)", value = CASE$N, min = 2, step = 1),
              numericInput("null_se", "H₀: true difference", value = CASE$null, step = 0.5),
              numericInput("alt_se", "Hₐ: true difference", value = CASE$alt, step = 0.5)
            ),
            p(class = "small text-muted mb-1",
              "Case study: d̂ = 8 points with p = 0.015, so SE = 8 / 2.4 ≈ 3.3 points; N = 2972;",
              "a realistic effect is about 1 point.")
          ),
          conditionalPanel(
            "input.mode != 'std'",
            checkboxInput("lock_axes", "Lock axes (so changing SE, σ or n visibly changes curve width; untick and re-tick to reset)",
                          value = TRUE)
          )
        ),
        div(
          sliderInput("alpha", "Significance level (α)", min = 0.01, max = 0.20, value = 0.05,
                      step = 0.01, width = "100%"),
          radioButtons("tails", NULL, inline = TRUE,
                       choices = c("Two-tailed" = 2, "One-tailed" = 1), selected = 2)
        )
      )
    )
  ),

  # Charts --------------------------------------------------------------------
  layout_columns(
    col_widths = c(8, 4), min_height = "520px",
    card(full_screen = TRUE, min_height = "520px",
         card_header(textOutput("distTitle", inline = TRUE)),
         toggle_buttons("show", LAYERS, selected = setdiff(names(LAYERS), "numbers")),
         plotlyOutput("distPlot", height = "100%")),
    card(full_screen = TRUE, min_height = "520px",
         card_header("Power curve: power vs. sample size"),
         plotlyOutput("curvePlot", height = "100%"))
  ),

  # Stat tiles ----------------------------------------------------------------
  layout_columns(
    fill = FALSE, col_widths = c(3, 3, 3, 3),
    stat_tile("STATISTICAL POWER (1 − β)", "power", "power_sub", COL_POWER),
    stat_tile("CRITICAL VALUE", "crit", "crit_sub", COL_NULL),
    stat_tile("TYPE II ERROR (β)", "beta", "beta_sub", COL_BETA, "black"),
    stat_tile("EXAGGERATION (TYPE M)", "typeM", "typeM_sub", COL_MAG)
  ),

  p(class = "small text-muted mb-0",
    "z-test of a difference. Standardized: SE = √(2/n), effect size = (μ₁ − μ₂)/σ. Raw units: SE = σ√(2/n).",
    "Known SE: the power curve keeps the same design and scales SE by √(N_study / N).",
    "Exaggeration = average |significant estimate − H₀| ÷ |true effect|. One-tailed tests reject in the direction of Hₐ.",
    "Power, β and exaggeration are hidden until “Show numbers” is on.",
    "Hover for values · drag to zoom · double-click to reset · click the power curve to set n ·",
    "expand icon (bottom-right of a card) for full screen.")
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$show_all,  updateCheckboxGroupInput(session, "show", selected = names(LAYERS)))
  observeEvent(input$show_none, updateCheckboxGroupInput(session, "show", selected = character(0)))

  observeEvent(input$case_study, {
    updateRadioButtons(session, "mode", selected = "se")
    updateNumericInput(session, "se_in",   value = CASE$se)
    updateNumericInput(session, "N_in",    value = CASE$N)
    updateNumericInput(session, "null_se", value = CASE$null)
    updateNumericInput(session, "alt_se",  value = CASE$alt)
    updateSliderInput(session, "alpha", value = CASE$alpha)
    updateRadioButtons(session, "tails", selected = 2)
  })

  st <- reactive({
    tails <- as.numeric(input$tails)
    mode  <- if (is.null(input$mode)) "std" else input$mode
    ok    <- function(v) length(v) == 4 && all(!is.na(v))
    if (mode == "raw") {
      validate(
        need(ok(c(input$n_raw, input$sd, input$null_mean, input$alt_mean)), "Fill in all four inputs."),
        need(input$n_raw >= 2, "Sample size must be at least 2."),
        need(input$sd > 0, "σ must be positive.")
      )
      n <- input$n_raw; sd <- input$sd; k <- sd * sqrt(2)
      m0 <- input$null_mean; delta <- input$alt_mean - input$null_mean
    } else if (mode == "se") {
      validate(
        need(ok(c(input$se_in, input$N_in, input$null_se, input$alt_se)), "Fill in all four inputs."),
        need(input$N_in >= 2, "Sample size must be at least 2."),
        need(input$se_in > 0, "The standard error must be positive.")
      )
      n <- input$N_in; sd <- NA_real_; k <- input$se_in * sqrt(n)
      m0 <- input$null_se; delta <- input$alt_se - input$null_se
    } else {
      n <- input$n; sd <- 1; k <- sqrt(2); m0 <- 0; delta <- input$d
    }
    se <- k / sqrt(n)
    s <- list(mode = mode, scaled = mode != "std", tails = tails, alpha = input$alpha,
              n = n, k = k, sd = sd, se = se, m0 = m0, delta = delta,
              d = delta / sd, lam = delta / se, z = zcrit(input$alpha, tails),
              side = if (delta < 0) -1 else 1)
    s$lo_on <- tails == 2 || s$side < 0
    s$hi_on <- tails == 2 || s$side > 0
    s$power <- power_at(delta, n, s)
    s$beta  <- 1 - s$power
    s$typeM <- exaggeration(s$lam, s$z, s$lo_on, s$hi_on)
    s
  })

  # Labels that depend on the mode
  est_sym  <- function(s) switch(s$mode, std = "Z", raw = "x̄₁ − x̄₂", se = "d̂")
  par_sym  <- function(s) if (s$mode == "raw") "μ₁ − μ₂" else "d"
  n_text   <- function(n, s) if (s$mode == "se") sprintf("N = %s", fmt_n(n))
                             else sprintf("n = %s per group", fmt_n(n))
  eff_text <- function(s) if (s$mode == "se") sprintf("effect %g", s$delta) else sprintf("effect %.2f", abs(s$d))

  output$distTitle <- renderText(
    switch(st()$mode,
           std = "Critical regions: test statistic under H₀ and Hₐ",
           raw = "Critical regions: difference in sample means under H₀ and Hₐ",
           se  = "Critical regions: estimated difference under H₀ and Hₐ"))

  # Power / β / exaggeration numbers are only shown when "Show numbers" is on
  show_nums <- reactive("numbers" %in% input$show)
  HIDDEN     <- "—"
  HIDDEN_SUB <- "Hidden: turn on “Show numbers” above the graph"

  # Stat tiles
  output$power     <- renderText(if (show_nums()) sprintf("%.1f%%", 100 * st()$power) else HIDDEN)
  output$power_sub <- renderText({
    if (!show_nums()) return(HIDDEN_SUB)
    s <- st()
    n80 <- n_for_power(0.80, s$delta, s)
    if (s$delta == 0) "No effect: power = α"
    else if (is.na(n80)) "80% power needs more than 10 million"
    else if (s$power >= 0.8) sprintf("≥ 80%% target ✓  (80%% needs %s)", n_text(n80, s))
    else sprintf("80%% power needs %s", n_text(n80, s))
  })
  output$crit <- renderText({
    s <- st()
    if (!s$scaled) sprintf(if (s$tails == 2) "z* = ±%.2f" else "z* = %.2f",
                           if (s$tails == 1) s$side * s$z else s$z)
    else if (s$tails == 2) sprintf("%.2f, %.2f", s$m0 - s$z * s$se, s$m0 + s$z * s$se)
    else sprintf("%.2f", s$m0 + s$side * s$z * s$se)
  })
  output$crit_sub <- renderText({
    s <- st()
    if (s$scaled) {
      e <- est_sym(s)
      rule <- if (s$tails == 2) sprintf("|%s − %g| > %.2f", e, s$m0, s$z * s$se)
              else sprintf("%s %s %.2f", e, if (s$side > 0) ">" else "<", s$m0 + s$side * s$z * s$se)
      sprintf("Reject H₀ if %s  (SE = %.3g, z* = %.2f)", rule, s$se, s$z)
    } else {
      rule <- if (s$tails == 2) "|Z| > z*" else if (s$side > 0) "Z > z*" else "Z < z*"
      sprintf("Reject H₀ if %s;  λ = %.2f", rule, s$lam)
    }
  })
  output$beta     <- renderText(if (show_nums()) sprintf("%.1f%%", 100 * st()$beta) else HIDDEN)
  output$beta_sub <- renderText(if (show_nums()) "P(miss a real effect)" else HIDDEN_SUB)
  output$typeM <- renderText({
    s <- st()
    if (!show_nums() || is.na(s$typeM)) HIDDEN else sprintf("× %.1f", s$typeM)
  })
  output$typeM_sub <- renderText({
    if (!show_nums()) return(HIDDEN_SUB)
    s <- st()
    if (is.na(s$typeM)) "Undefined when the true effect is 0"
    else sprintf("significant estimates average %.3g vs true %.3g",
                 s$typeM * abs(s$delta), abs(s$delta))
  })

  # Axis ranges a plot of state `s` needs on its own plotting scale
  z_range <- function(s) if (s$lam >= 0) c(-4, max(6, s$lam + 4)) else c(min(-6, s$lam - 4), 4)
  needed_axes <- function(s) {
    sc <- if (s$scaled) s$se else 1
    list(x = (if (s$scaled) s$m0 else 0) + sc * z_range(s), y = 0.5 / sc)
  }

  # Locked axes (raw / known-SE modes): remember the axes when the lock is switched on
  # (or the mode changes). Afterwards the axes stay put, growing only if a curve would
  # otherwise run off the plot, so a smaller SE visibly narrows the curves.
  ref_axes <- reactiveVal(NULL)
  observeEvent(list(input$lock_axes, input$mode), {
    ref_axes(if (isTRUE(input$lock_axes) && !identical(input$mode, "std")) isolate(needed_axes(st())) else NULL)
  })

  # Distributions with critical regions ---------------------------------------
  # Everything is computed on the Z scale, then mapped to the plotting scale:
  # Z itself (standardized mode) or estimate = null + Z × SE (other modes).
  output$distPlot <- renderPlotly({
    s  <- st()
    sc <- if (s$scaled) s$se else 1
    x0 <- if (s$scaled) s$m0 else 0
    X  <- function(z) x0 + sc * z
    Y  <- function(y) y / sc
    xlab <- est_sym(s)

    # Displayed axis ranges (plotting scale); xr is the matching range on the Z scale
    ax  <- needed_axes(s)
    ref <- if (s$scaled) ref_axes() else NULL
    if (!is.null(ref)) ax <- list(x = range(ax$x, ref$x), y = max(ax$y, ref$y))
    xr   <- (ax$x - x0) / sc
    ytop <- ax$y
    x  <- seq(xr[1], xr[2], length.out = 700)
    lo <- if (s$lo_on) -s$z else -Inf
    hi <- if (s$hi_on)  s$z else  Inf

    piece <- function(a, b, mean) {
      a <- max(a, xr[1]); b <- min(b, xr[2]); if (a >= b) return(NULL)
      xs <- seq(a, b, length.out = 250); list(x = X(xs), y = Y(dnorm(xs, mean)))
    }
    # val = NULL shades the region without printing its probability
    region <- function(fig, pieces, col, name, val = NULL, opacity = 0.5) {
      pieces <- Filter(Negate(is.null), pieces)
      lbl <- if (is.null(val)) name else sprintf("%s = %.3f", name, val)
      for (i in seq_along(pieces))
        fig <- add_trace(fig, x = pieces[[i]]$x, y = pieces[[i]]$y, type = "scatter", mode = "lines",
                         fill = "tozeroy", fillcolor = toRGB(col, opacity), line = list(width = 0.5, color = col),
                         name = lbl, legendgroup = name, showlegend = i == 1,
                         hovertemplate = sprintf("<b>%s</b><extra></extra>", lbl))
      fig
    }

    show <- input$show
    if (is.null(show)) show <- character(0)
    on <- function(v) v %in% show

    fig <- plot_ly()
    ann <- list()
    shapes <- list()

    # Rejection region: grey background bands + critical value lines + labels
    if (on("reject")) {
      for (b in list(c(xr[1], lo), c(hi, xr[2]))) {
        b <- pmin(pmax(b, xr[1]), xr[2]); if (b[1] >= b[2]) next
        shapes <- c(shapes, list(list(type = "rect", xref = "x", yref = "y", x0 = X(b[1]), x1 = X(b[2]),
                                      y0 = 0, y1 = ytop, fillcolor = "rgba(0,0,0,0.06)",
                                      line = list(width = 0), layer = "below")))
        ann <- c(ann, list(list(x = X(mean(b)), y = 0.94 * ytop, text = "<i>Reject H<sub>0</sub></i>",
                                showarrow = FALSE, font = list(size = 12, color = "#333"))))
      }
      ann <- c(ann, list(list(x = X((max(lo, xr[1]) + min(hi, xr[2])) / 2), y = 0.94 * ytop,
                              text = "<i>Fail to reject H<sub>0</sub></i>",
                              showarrow = FALSE, font = list(size = 12, color = "#777"))))
      crit_z <- c(if (is.finite(lo)) lo, if (is.finite(hi)) hi)
      for (i in seq_along(crit_z)) {
        hov <- if (s$scaled) sprintf("<b>Critical value</b> %s = %.3f  (z = %.3f)<extra></extra>",
                                     xlab, X(crit_z[i]), crit_z[i])
               else sprintf("<b>Critical value</b> z* = %.3f<extra></extra>", crit_z[i])
        fig <- add_lines(fig, x = rep(X(crit_z[i]), 2), y = c(0, 0.9 * ytop), name = "Critical value",
                         legendgroup = "crit", showlegend = i == 1,
                         line = list(color = "black", dash = "dash", width = 2), hovertemplate = hov)
      }
    }

    # Shaded probabilities (power / β values only when "Show numbers" is on)
    nums <- on("numbers")
    if (on("beta"))  fig <- region(fig, list(piece(lo, hi, s$lam)), COL_BETA, "β (miss)",
                                   if (nums) s$beta)
    if (on("power")) fig <- region(fig, list(piece(-Inf, lo, s$lam), piece(hi, Inf, s$lam)), COL_POWER, "Power",
                                   if (nums) s$power)
    if (on("alpha")) fig <- region(fig, list(piece(-Inf, lo, 0), piece(hi, Inf, 0)), COL_ALPHA, "α (false alarm)", s$alpha)

    # Curves
    hov_curve <- function(lbl) sprintf("<b>%s</b>  %s = %%{x:.2f}<br>density %%{y:.3f}<extra></extra>", lbl, xlab)
    if (on("null")) {
      fig <- add_lines(fig, x = X(x), y = Y(dnorm(x, 0)),
                       name = if (s$scaled) sprintf("H₀: %s = %g", par_sym(s), s$m0) else "H₀: no effect",
                       line = list(color = COL_NULL, width = 3.5), hovertemplate = hov_curve("H₀"))
      ann <- c(ann, list(list(x = X(0), y = Y(0.43), text = "<b>H<sub>0</sub></b>", showarrow = FALSE,
                              font = list(color = COL_NULL, size = 20))))
    }
    if (on("alt")) {
      fig <- add_lines(fig, x = X(x), y = Y(dnorm(x, s$lam)),
                       name = switch(s$mode,
                                     std = sprintf("Hₐ: effect size = %.2f", s$d),
                                     raw = sprintf("Hₐ: μ₁ − μ₂ = %g (effect size %.2f)", s$m0 + s$delta, s$d),
                                     se  = sprintf("Hₐ: d = %g", s$m0 + s$delta)),
                       line = list(color = COL_ALT, width = 3.5), hovertemplate = hov_curve("Hₐ"))
      ann <- c(ann, list(list(x = X(s$lam), y = Y(0.43), text = "<b>H<sub>A</sub></b>", showarrow = FALSE,
                              font = list(color = COL_ALT, size = 20), yshift = if (abs(s$lam) < 0.6) 22 else 0)))
    }

    # Big numbers in the corner
    if (nums) {
      txt <- paste(c(sprintf("<span style='color:#1B7F45'><b>Power = %.1f%%</b></span>", 100 * s$power),
                     sprintf("<span style='color:#B5651D'><b>β = %.1f%%</b></span>", 100 * s$beta),
                     if (!is.na(s$typeM))
                       sprintf("<span style='color:%s'><b>Exaggeration × %.1f</b></span>", COL_MAG, s$typeM)),
                   collapse = "<br>")
      ann <- c(ann, list(list(xref = "paper", yref = "paper", x = 0.99, y = 0.93, xanchor = "right", yanchor = "top",
                              align = "right", showarrow = FALSE, font = list(size = 16),
                              bgcolor = "rgba(255,255,255,0.85)", text = txt)))
    }

    # keep the axes even if every layer is hidden
    if (!length(show)) fig <- add_lines(fig, x = X(xr), y = c(0, 0), line = list(color = "grey80"),
                                        hoverinfo = "skip", showlegend = FALSE)

    fig |>
      layout(xaxis = list(title = switch(s$mode, std = "Test statistic Z",
                                         raw = "Difference in sample means (x̄₁ − x̄₂)",
                                         se  = "Estimated difference (d̂)"),
                          range = X(xr), zeroline = FALSE),
             yaxis = list(title = "Density", range = c(0, ytop)),
             annotations = ann, shapes = shapes, font = list(size = 12), hovermode = "closest",
             legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom"),
             margin = list(t = 10), uirevision = "keep") |>
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
  })

  # Power curve ------------------------------------------------------------------
  # Reference effect sizes 0.2 / 0.5 / 0.8 are in SD units (σ in raw mode), pointing
  # in the same direction as the current alternative. Known-SE mode has no σ, so the
  # reference curves are omitted there.
  REF_D     <- c(0.2, 0.5, 0.8)
  ref_delta <- function(dd, s) s$side * dd * s$sd
  same_d    <- function(dd, s) isTRUE(all.equal(dd, round(abs(s$d), 2)))
  show_refs <- function(s) Filter(function(dd) s$mode != "se" && !same_d(dd, s), REF_D)

  # Direct labels: each curve is labelled where it crosses a set power level
  # (levels are staggered so labels do not collide). AX maps n to axis coordinates
  # (plotly annotations on a log axis use log10 units).
  curve_labels <- function(s, nmax, AX) {
    lab <- function(delta, txt, col, level, bold = FALSE) {
      nl <- if (delta != 0 && level > s$alpha) n_for_power(level, delta, s) else NA
      if (is.na(nl) || nl > nmax) return(NULL)
      list(x = AX(nl), y = level, text = if (bold) paste0("<b>", txt, "</b>") else txt,
           xanchor = "left", xshift = 8, showarrow = FALSE, font = list(color = col, size = 11),
           bgcolor = "rgba(255,255,255,0.8)")
    }
    refs <- lapply(show_refs(s), function(dd)
      lab(ref_delta(dd, s), sprintf("effect %.1f", dd), "grey40", level = c(0.45, 0.6, 0.92)[match(dd, REF_D)]))
    c(Filter(Negate(is.null), c(refs, list(lab(s$delta, eff_text(s), COL_ALT, 0.3, TRUE)))),
      list(list(x = AX(nmax), y = 0.8, text = "80% target", xanchor = "right", yanchor = "bottom",
                showarrow = FALSE, font = list(size = 10))))
  }

  output$curvePlot <- renderPlotly({
    s <- st()
    nums  <- show_nums()
    log_x <- s$mode == "se"
    if (log_x) {
      # log scale wide enough to show where 80% power is reached
      n80  <- n_for_power(0.80, s$delta, s)
      nmin <- max(2, s$n / 10)
      nmax <- min(1e7, max(s$n * 10, if (!is.na(n80)) 1.5 * n80 else 0))
      nn   <- exp(seq(log(nmin), log(nmax), length.out = 300))
      AX   <- log10
      xaxis <- list(title = "Total sample size N (log scale)", type = "log", range = log10(c(nmin, nmax)))
    } else {
      nmin <- 2
      nmax <- max(300, s$n * 1.2)
      nn   <- seq(nmin, nmax, length.out = 300)
      AX   <- identity
      xaxis <- list(title = "Sample size per group (n)", range = c(0, nmax))
    }
    fig <- plot_ly(source = "curve")

    # faint comparison curves for effect sizes 0.2 / 0.5 / 0.8
    for (dd in show_refs(s))
      fig <- add_lines(fig, x = nn, y = power_at(ref_delta(dd, s), nn, s), name = sprintf("effect %.1f", dd),
                       line = list(color = "grey", width = 1.5, dash = "dot"), legendgroup = "ref",
                       hovertemplate = if (nums) sprintf("effect %.1f: %%{y:.1%%}<extra></extra>", dd)
                                       else sprintf("effect %.1f<extra></extra>", dd))

    fig |>
      add_lines(x = c(nmin, nmax), y = c(0.8, 0.8), name = "80% target",
                line = list(color = "black", dash = "dash", width = 1), hoverinfo = "skip") |>
      add_lines(x = nn, y = power_at(s$delta, nn, s), name = paste(eff_text(s), "(current)"),
                line = list(color = COL_ALT, width = 4),
                hovertemplate = if (nums) "<b>current: %{y:.1%}</b><extra></extra>"
                                else "<b>current</b><extra></extra>") |>
      add_markers(x = s$n, y = s$power, name = "You are here", showlegend = FALSE,
                  marker = list(size = 16, color = COL_ALT, line = list(color = "white", width = 2)),
                  hovertemplate = if (nums) sprintf("<b>%s</b><br>power %.1f%%<extra></extra>",
                                                    n_text(s$n, s), 100 * s$power)
                                  else sprintf("<b>%s</b><extra></extra>", n_text(s$n, s))) |>
      layout(xaxis = xaxis,
             yaxis = list(title = "Power", tickformat = ".0%", range = c(0, 1.03)),
             hovermode = "x unified", font = list(size = 11), showlegend = FALSE,
             annotations = curve_labels(s, nmax, AX), margin = list(t = 10)) |>
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d")) |>
      event_register("plotly_click")
  })

  # Click the power curve -> set n (known-SE mode: set N and rescale SE to match)
  observeEvent(event_data("plotly_click", source = "curve"), {
    d <- event_data("plotly_click", source = "curve")
    req(d$x)
    n <- round(d$x[1])
    switch(input$mode,
      raw = updateNumericInput(session, "n_raw", value = max(2, n)),
      se  = {
        n <- max(2, n)
        updateNumericInput(session, "se_in", value = signif(input$se_in * sqrt(input$N_in / n), 4))
        updateNumericInput(session, "N_in", value = n)
      },
      {
        n <- max(5, n)
        if (n > 300) updateSliderInput(session, "n", max = n)
        updateSliderInput(session, "n", value = n)
      })
  })
}

shinyApp(ui, server)

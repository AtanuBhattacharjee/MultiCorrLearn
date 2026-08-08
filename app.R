# =============================================================================
# MultiCorrLearn
# Longitudinal Methods Platform — IoPPN, King's College London
#
# Why site-level dependence inflates false positives and shrinks the effective
# sample size. Simulation only; no data is uploaded or stored.
# =============================================================================

library(shiny)

NAVY <- "#0a2d50"; RED <- "#e12726"; GREY <- "#4d545e"
RULE <- "#d9dde3"; MIDBLU <- "#7f93ab"

css <- "
body{background:#fff;color:#1b1f26;font-family:'Inter',Helvetica,Arial,sans-serif}
.brandbar{background:#0a2d50;color:#fff;padding:10px 18px;font-size:13px}
.brandbar span{color:#a9bdd4;font-size:10px;letter-spacing:.1em;text-transform:uppercase;
  margin-left:14px;padding-left:14px;border-left:1px solid #2c4c72}
.titlebar{border-top:3px solid #e12726;border-bottom:1px solid #d9dde3;padding:16px 18px;margin-bottom:18px}
.titlebar h2{margin:0;color:#0a2d50;font-size:24px;font-weight:600}
.titlebar p{margin:6px 0 0;color:#4d545e;font-size:14px;max-width:74ch}
.well{background:#f2f4f7;border:1px solid #d9dde3;border-top:3px solid #0a2d50;border-radius:0;box-shadow:none}
.nav-tabs>li.active>a{border-top:3px solid #e12726!important;color:#0a2d50!important;font-weight:600}
.nav-tabs>li>a{color:#4d545e}
h4{color:#0a2d50;font-weight:600;margin-top:4px}
.stepnote{border-left:3px solid #e12726;background:#f2f4f7;padding:12px 16px;margin:14px 0;
  font-size:14px;color:#4d545e}
.readout{display:flex;flex-wrap:wrap;gap:12px;margin:14px 0}
.readout div{background:#f2f4f7;padding:12px 16px;min-width:150px;flex:1}
.readout .lab{font-size:10px;letter-spacing:.12em;text-transform:uppercase;color:#4d545e}
.readout .val{font-size:24px;font-weight:600;color:#0a2d50;margin-top:4px}
.readout .note{font-size:11px;color:#4d545e;margin-top:2px}
.footnote{border-top:1px solid #d9dde3;margin-top:24px;padding-top:14px;font-size:12px;color:#4d545e}
"

# one simulated study: sites split between two arms, outcome with a site effect
one_study <- function(k, n, icc, effect = 0) {
  sd_site <- sqrt(icc); sd_err <- sqrt(1 - icc)
  arm <- rep(0:1, length.out = k)
  u <- rnorm(k, 0, sd_site)
  site <- rep(seq_len(k), each = n)
  y <- u[site] + effect * arm[site] + rnorm(k * n, 0, sd_err)
  list(y = y, site = site, arm = arm[site], k = k, n = n)
}

# naive analysis: every participant treated as independent
p_naive <- function(s) {
  suppressWarnings(stats::t.test(s$y[s$arm == 1], s$y[s$arm == 0])$p.value)
}

# cluster-aware analysis: site means as the unit
p_cluster <- function(s) {
  m <- tapply(s$y, s$site, mean)
  a <- tapply(s$arm, s$site, function(x) x[1])
  if (sum(a == 1) < 2 || sum(a == 0) < 2) return(NA_real_)
  suppressWarnings(stats::t.test(m[a == 1], m[a == 0])$p.value)
}

ui <- fluidPage(
  tags$head(tags$style(HTML(css)), tags$title("MultiCorrLearn")),
  div(class = "brandbar", strong("King's College London"),
      span("Institute of Psychiatry, Psychology & Neuroscience")),
  div(class = "titlebar", h2("MultiCorrLearn"),
      p(paste("Participants recruited at the same site resemble each other.",
              "Leave that out of the model and the test is no longer at the",
              "level you set it. Everything here is simulated."))),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("The design"),
      sliderInput("k", "Sites", 4, 40, 10, step = 2),
      sliderInput("n", "Participants per site", 5, 120, 40, step = 5),
      sliderInput("icc", "Intraclass correlation", 0, 0.30, 0.05, step = 0.01),
      tags$hr(),
      h4("The simulation"),
      sliderInput("reps", "Studies simulated", 100, 1000, 300, step = 100),
      numericInput("seed", "Seed", 1, min = 1, max = 9999),
      actionButton("run", "Run the simulation", class = "btn-primary"),
      div(class = "footnote", "Simulated data only.")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("1 — The cost",
          div(class = "stepnote",
              paste("The design effect is the factor by which clustering inflates",
                    "the variance. Divide your sample by it and you have what the",
                    "analysis actually has to work with.")),
          uiOutput("cost_stats"),
          fluidRow(
            column(6, h4("Design effect against site size"),
                   plotOutput("p_de", height = "330px")),
            column(6, h4("One simulated study"),
                   plotOutput("p_data", height = "330px")))),

        tabPanel("2 — False positives",
          div(class = "stepnote",
              paste("With no true effect, a test set at five per cent should",
                    "reject five per cent of the time. Run the simulation and",
                    "compare the naive analysis with one that respects the sites.")),
          uiOutput("fp_stats"),
          h4("Distribution of p-values under the null"),
          plotOutput("p_ecdf", height = "380px"),
          p(class = "footnote",
            paste("Under a correct test the p-values are uniform, so the curve",
                  "follows the diagonal. A curve bowed above the diagonal means",
                  "small p-values arrive too often."))),

        tabPanel("3 — Type I error curve",
          div(class = "stepnote",
              "How the false-positive rate responds as the correlation rises."),
          plotOutput("p_curve", height = "420px")),

        tabPanel("Exercises",
          h4("Five exercises"),
          tags$ol(
            tags$li(paste("Set the intraclass correlation to 0.02, a value most",
                          "people would call negligible, and the site size to 100.",
                          "What is the design effect? Explain why the correlation",
                          "alone is not the thing to judge.")),
            tags$li(paste("Hold the total sample fixed at about 800. Compare 8 sites",
                          "of 100 with 40 sites of 20. Which design retains more",
                          "information, and why?")),
            tags$li(paste("Run the null simulation with ICC 0.10. Report the",
                          "false-positive rate of the naive analysis. State what",
                          "that means for a literature built on such analyses.")),
            tags$li(paste("On tab 2, describe the shape of the naive curve relative",
                          "to the diagonal in one sentence a non-statistician",
                          "would understand.")),
            tags$li(paste("Your study has 12 sites and an anticipated ICC of 0.05.",
                          "How many participants per site would you need to recover",
                          "the effective sample size of 600 independent",
                          "participants?"))))
      )
    )
  )
)

server <- function(input, output, session) {

  de <- reactive(1 + (input$n - 1) * input$icc)

  output$cost_stats <- renderUI({
    total <- input$k * input$n
    div(class = "readout",
        div(div(class = "lab", "Recruited"), div(class = "val", format(total, big.mark = ",")),
            div(class = "note", sprintf("%d sites of %d", input$k, input$n))),
        div(div(class = "lab", "Design effect"), div(class = "val", sprintf("%.2f", de()))),
        div(div(class = "lab", "Effective sample size"),
            div(class = "val", format(round(total / de()), big.mark = ",")),
            div(class = "note", sprintf("%.0f%% of those recruited", 100 / de()))),
        div(div(class = "lab", "Participants lost"),
            div(class = "val", format(round(total - total / de()), big.mark = ",")),
            div(class = "note", "in information, not in dropout")))
  })

  output$p_de <- renderPlot({
    ns <- seq(5, 120, by = 5)
    op <- par(mar = c(4.5, 5, 2, 1)); on.exit(par(op))
    curves <- c(0.01, 0.05, 0.10, 0.20)
    yr <- c(1, max(1 + (max(ns) - 1) * max(curves)))
    plot(NA, xlim = range(ns), ylim = yr, bty = "n",
         xlab = "Participants per site", ylab = "Design effect",
         col.lab = GREY, col.axis = GREY)
    abline(h = pretty(yr, 5), col = RULE)
    cols <- c("#c8d3e0", MIDBLU, NAVY, RED)
    for (i in seq_along(curves))
      lines(ns, 1 + (ns - 1) * curves[i], col = cols[i], lwd = 2.4)
    points(input$n, de(), pch = 19, col = RED, cex = 1.8)
    legend("topleft", bty = "n", cex = 0.85, text.col = GREY,
           legend = sprintf("ICC %.2f", curves), col = cols, lwd = 2.4)
  })

  output$p_data <- renderPlot({
    set.seed(input$seed)
    s <- one_study(input$k, min(input$n, 30), input$icc)
    op <- par(mar = c(4.5, 5, 2, 1)); on.exit(par(op))
    plot(jitter(s$site, 0.6), s$y, pch = 19, cex = 0.5,
         col = ifelse(s$arm == 1, RED, NAVY), bty = "n",
         xlab = "Site", ylab = "Outcome", col.lab = GREY, col.axis = GREY)
    m <- tapply(s$y, s$site, mean)
    segments(seq_along(m) - 0.4, m, seq_along(m) + 0.4, m, col = GREY, lwd = 2.5)
    legend("topright", bty = "n", cex = 0.85, text.col = GREY,
           legend = c("arm A", "arm B", "site mean"),
           col = c(NAVY, RED, GREY), pch = c(19, 19, NA), lwd = c(NA, NA, 2.5))
  })

  sims <- eventReactive(input$run, {
    set.seed(input$seed)
    withProgress(message = "Simulating studies", value = 0, {
      pn <- numeric(input$reps); pc <- numeric(input$reps)
      for (i in seq_len(input$reps)) {
        if (i %% 25 == 0) incProgress(25 / input$reps)
        s <- one_study(input$k, input$n, input$icc, effect = 0)
        pn[i] <- p_naive(s); pc[i] <- p_cluster(s)
      }
      list(naive = pn, cluster = pc[!is.na(pc)])
    })
  }, ignoreNULL = FALSE)

  output$fp_stats <- renderUI({
    s <- sims()
    div(class = "readout",
        div(div(class = "lab", "Naive analysis"),
            div(class = "val", sprintf("%.1f%%", 100 * mean(s$naive < 0.05))),
            div(class = "note", "rejections at the 5% level")),
        div(div(class = "lab", "Site-aware analysis"),
            div(class = "val", sprintf("%.1f%%", 100 * mean(s$cluster < 0.05))),
            div(class = "note", "should be close to 5%")),
        div(div(class = "lab", "Design effect"), div(class = "val", sprintf("%.2f", de()))),
        div(div(class = "lab", "Studies simulated"), div(class = "val", input$reps)))
  })

  output$p_ecdf <- renderPlot({
    s <- sims()
    op <- par(mar = c(4.5, 5, 2, 1)); on.exit(par(op))
    xs <- seq(0, 1, length.out = 300)
    plot(NA, xlim = c(0, 1), ylim = c(0, 1), bty = "n",
         xlab = "p-value", ylab = "Cumulative proportion of studies",
         col.lab = GREY, col.axis = GREY)
    abline(h = seq(0, 1, 0.25), col = RULE)
    lines(xs, xs, col = GREY, lty = 3, lwd = 1.5)
    lines(xs, stats::ecdf(s$naive)(xs), col = RED, lwd = 2.6)
    lines(xs, stats::ecdf(s$cluster)(xs), col = NAVY, lwd = 2.6)
    abline(v = 0.05, col = RED, lty = 3)
    legend("bottomright", bty = "n", cex = 0.9, text.col = GREY,
           legend = c("clustering ignored", "site-aware", "correct test"),
           col = c(RED, NAVY, GREY), lwd = c(2.6, 2.6, 1.5), lty = c(1, 1, 3))
  })

  output$p_curve <- renderPlot({
    iccs <- seq(0, 0.30, by = 0.02)
    set.seed(input$seed)
    reps <- max(100, round(input$reps / 3))
    withProgress(message = "Sweeping the correlation", value = 0, {
      rate <- vapply(iccs, function(ic) {
        incProgress(1 / length(iccs))
        mean(replicate(reps, p_naive(one_study(input$k, input$n, ic))) < 0.05)
      }, numeric(1))
    })
    op <- par(mar = c(4.5, 5, 2, 1)); on.exit(par(op))
    plot(NA, xlim = range(iccs), ylim = c(0, max(0.3, max(rate) * 1.1)), bty = "n",
         xlab = "Intraclass correlation", ylab = "False-positive rate",
         col.lab = GREY, col.axis = GREY)
    abline(h = pretty(c(0, max(rate)), 4), col = RULE)
    abline(h = 0.05, col = RED, lty = 3)
    text(max(iccs), 0.05, "nominal 5%", pos = 3, col = GREY, cex = 0.85)
    lines(iccs, rate, col = NAVY, lwd = 2.6)
    points(iccs, rate, pch = 19, col = NAVY, cex = 1.1)
    points(input$icc, rate[which.min(abs(iccs - input$icc))], pch = 19,
           col = RED, cex = 1.9)
  })
}

shinyApp(ui, server)

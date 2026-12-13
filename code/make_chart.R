###############################################################################
# Interactive chart for the website: "Same score, different self-image"
# Exley & Kessler (2022), The Gender Gap in Self-Promotion, QJE 137(3)
#
# Creates chart.html (plotly, self-contained) in the repository root.
# Run from the repository root:   Rscript code/make_chart.R
# Data: authors' replication package, https://doi.org/10.7910/DVN/YSWKHY
#       (copied to data/main.dta)
#
# The chart compares women and men WITH THE SAME TEST SCORE (x-axis). A dropdown
# switches between three outcomes:
#   1. how many questions they believed they got right (all math versions,
#      same sample as Figure I of the paper), with a "perfect guess" line
#   2. the 0-100 self-rating "I performed well" before learning the score
#   3. the same self-rating after learning the score
# (2) and (3) use all evaluations of own math performance (Panel L of
# Tables II and III).
###############################################################################

suppressPackageStartupMessages({
  library(haven)
  library(plotly)
  library(htmlwidgets)
})

main <- zap_labels(read_dta("data/main.dta"))
# NOTE: sample dummies are 1 or missing (not 0), so subset with which()
allmath <- main[which(main$allmath == 1), ]
allself <- main[which(main$allself == 1), ]

col_w <- "#c4622d"   # women
col_m <- "#2a64a8"   # men

# Very few people scored below 3 or above 16, so the tails are pooled
# to avoid averages based on a handful of people.
score_bin <- function(x) pmin(pmax(x, 2), 17)
bin_label <- function(b) ifelse(b == 2, "0-2", ifelse(b == 17, "17-20", as.character(b)))

# Mean, 95% CI and n by score bin and gender
by_score <- function(d, v) {
  d <- d[!is.na(d[[v]]), ]
  d$bin <- score_bin(d$num_correct)
  out <- do.call(rbind, lapply(split(d, list(d$bin, d$female)), function(g) {
    if (!nrow(g)) return(NULL)
    se <- sd(g[[v]]) / sqrt(nrow(g))
    data.frame(bin = g$bin[1], female = g$female[1], mean = mean(g[[v]]),
               lo = mean(g[[v]]) - 1.96 * se, hi = mean(g[[v]]) + 1.96 * se, n = nrow(g))
  }))
  out <- out[order(out$female, out$bin), ]
  # gender gap at each score, for the hover text
  w <- out[out$female == 1, ]; m <- out[out$female == 0, ]
  gap <- setNames(w$mean - m$mean[match(w$bin, m$bin)], w$bin)
  out$gap <- gap[as.character(out$bin)]
  out
}

views <- list(
  list(var = "belief", data = allmath, unit = "questions", digits = 1,
       label = "Questions they believed they got right",
       ytitle = "Believed number of correct answers (out of 20)", yrange = c(0, 20.5)),
  list(var = "perf_1", data = allself, unit = "points", digits = 1,
       label = "Self-rating before learning their score",
       ytitle = "\"I performed well on the test\" (0-100)", yrange = c(0, 100)),
  list(var = "perf_2", data = allself, unit = "points", digits = 1,
       label = "Self-rating after learning their score",
       ytitle = "\"I performed well on the test\" (0-100)", yrange = c(0, 100))
)

hover_txt <- function(s, who, unit, digits) {
  f <- function(x) formatC(x, format = "f", digits = digits)
  sprintf(paste0("<b>%s</b> with %s correct<br>Average: %s %s<br>",
                 "95%% CI: %s to %s<br>Number of people: %d%s<extra></extra>"),
          who, bin_label(s$bin), f(s$mean), unit, f(s$lo), f(s$hi), s$n,
          if (who == "Women") sprintf("<br>Gap to men: %s %s", f(s$gap), unit) else "")
}

p <- plot_ly()
vis <- list()       # which traces are visible in each view
k <- 0
for (i in seq_along(views)) {
  v <- views[[i]]
  s <- by_score(v$data, v$var)
  ids <- c()
  if (i == 1) {     # 45-degree line: belief = actual score
    p <- add_trace(p, x = c(0, 20), y = c(0, 20), type = "scatter", mode = "lines",
                   line = list(color = "#9aa1ad", width = 1.5, dash = "dot"),
                   name = "Perfect guess", hoverinfo = "skip", visible = TRUE)
    k <- k + 1; ids <- c(ids, k)
  }
  for (g in c(1, 0)) {
    sg <- s[s$female == g, ]
    who <- if (g == 1) "Women" else "Men"
    p <- add_trace(p, x = sg$bin, y = sg$mean, type = "scatter", mode = "lines+markers",
                   name = who, legendgroup = who, showlegend = TRUE,
                   line = list(color = if (g == 1) col_w else col_m, width = 2.5,
                               dash = if (g == 1) "solid" else "dash"),
                   marker = list(color = if (g == 1) col_w else col_m, size = 9,
                                 symbol = if (g == 1) "circle" else "diamond",
                                 line = list(color = "#ffffff", width = 1.5)),
                   error_y = list(type = "data", symmetric = FALSE,
                                  array = sg$hi - sg$mean, arrayminus = sg$mean - sg$lo,
                                  color = if (g == 1) col_w else col_m,
                                  thickness = 1, width = 0),
                   hovertemplate = hover_txt(sg, who, v$unit, v$digits),
                   visible = (i == 1))
    k <- k + 1; ids <- c(ids, k)
  }
  vis[[i]] <- ids
}
n_traces <- k

buttons <- lapply(seq_along(views), function(i) {
  v <- views[[i]]
  list(method = "update", label = v$label,
       args = list(list(visible = seq_len(n_traces) %in% vis[[i]]),
                   list(yaxis = list(title = list(text = v$ytitle), range = v$yrange,
                                     gridcolor = "#eceef2", zeroline = FALSE,
                                     fixedrange = TRUE))))
})

font <- "system-ui, -apple-system, Segoe UI, Roboto, sans-serif"
p <- layout(p,
  font = list(family = font, size = 13, color = "#1d2433"),
  paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff",
  margin = list(l = 70, r = 20, t = 70, b = 90),
  xaxis = list(title = list(text = "Actual number of correct answers (out of 20)"),
               tickvals = 2:17, ticktext = bin_label(2:17), range = c(1.5, 17.5),
               gridcolor = "#eceef2", zeroline = FALSE, fixedrange = TRUE),
  yaxis = list(title = list(text = views[[1]]$ytitle), range = views[[1]]$yrange,
               gridcolor = "#eceef2", zeroline = FALSE, fixedrange = TRUE),
  legend = list(orientation = "h", x = 0, y = -0.2, xanchor = "left"),
  hovermode = "closest",
  hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#c9ced8",
                    font = list(family = font, size = 13, color = "#1d2433")),
  updatemenus = list(list(
    type = "dropdown", active = 0, buttons = buttons,
    x = 0, xanchor = "left", y = 1.17, yanchor = "top",
    bgcolor = "#eaf1f8", bordercolor = "#2f5d8a", font = list(size = 13))),
  annotations = list(list(
    text = "Show:", x = 0, xref = "paper", xanchor = "right", xshift = -8,
    y = 1.155, yref = "paper", yanchor = "top", showarrow = FALSE,
    font = list(size = 13, color = "#5b6475")))
)
p <- config(p, displaylogo = FALSE, responsive = TRUE,
            modeBarButtonsToRemove = c("zoom2d", "pan2d", "select2d", "lasso2d",
                                       "zoomIn2d", "zoomOut2d", "autoScale2d",
                                       "resetScale2d", "hoverClosestCartesian",
                                       "hoverCompareCartesian", "toggleSpikelines"))
p$sizingPolicy$padding <- 8
p$sizingPolicy$browser$fill <- TRUE

saveWidget(p, "chart.html", selfcontained = TRUE,
           title = "Same score, different self-image")
unlink("chart_files", recursive = TRUE)
message("Saved chart.html")

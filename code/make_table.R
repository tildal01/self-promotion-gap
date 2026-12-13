###############################################################################
# Interactive results table for the website: "How big is the gap, and does it
# go away?"   Exley & Kessler (2022), The Gender Gap in Self-Promotion, QJE
#
# Creates table.html (DT, self-contained) in the repository root.
# Run from the repository root:   Rscript code/make_table.R
# Data: authors' replication package, https://doi.org/10.7910/DVN/YSWKHY
#       (copied to data/main.dta, data/main_long.dta, data/youth_long.dta)
#
# Every number is the coefficient on Female from an OLS regression of a 0-100
# self-evaluation on Female and one dummy per test score (performance fixed
# effects, no constant), with robust (HC1) standard errors, as in the paper
# (Stata: regress y female ncorr*, noconstant vce(robust)).
# One row per comparison; filters let readers switch between groups of results,
# samples (adults, pupils by grade) and before/after learning the score.
###############################################################################

suppressPackageStartupMessages({
  library(haven)
  library(sandwich)
  library(lmtest)
  library(DT)
  library(htmlwidgets)
})

rd <- function(f) zap_labels(read_dta(file.path("data", f)))
main_long <- rd("main_long.dta")
youth     <- rd("youth_long.dta")
# NOTE: sample dummies (t_*, allself, uninform, inform) are 1 or missing, not 0.
pick <- function(d, ...) {
  keep <- Reduce(`&`, lapply(list(...), function(v) d[[v]] == 1))
  d[which(keep), ]
}

outcomes <- c(perf_    = "Performance (\"I performed well\")",
              apply_   = "Willingness to apply for a job",
              succeed_ = "Expected success in the job")

# Performance dummies that vary in the sample (Stata drops empty ones itself)
fe_cols <- function(d) {
  nc <- grep("^ncorr\\d+$", names(d), value = TRUE)
  nc[colSums(d[nc] == 1, na.rm = TRUE) > 0]
}

# OLS with HC1 SEs; returns the estimate for `keep` (or a linear combination)
est <- function(d, y, x = "female", fe = TRUE, keep = "female", comb = NULL) {
  d <- d[complete.cases(d[c(y, x)]), , drop = FALSE]
  rhs <- c(x, if (fe) fe_cols(d))
  m <- lm(reformulate(rhs, y, intercept = !fe), data = d)
  V <- vcovHC(m, type = "HC1")
  if (is.null(comb)) { b <- coef(m)[keep]; se <- sqrt(V[keep, keep]) }
  else { L <- setNames(rep(0, length(coef(m))), names(coef(m))); L[names(comb)] <- comb
         b <- sum(L * coef(m)); se <- sqrt(drop(t(L) %*% V %*% L)) }
  data.frame(est = unname(b), se = unname(se), N = nobs(m))
}

rows <- list()
add <- function(group, spec, sample, known, d, ...) {
  for (y in names(outcomes)) {
    r <- est(d, y, ...)
    rows[[length(rows) + 1]] <<- data.frame(group = group, spec = spec, sample = sample,
                                            known = known, outcome = outcomes[[y]], r)
  }
}

## 1. Main result and learning the true score --------------------------------
for (j in c("uninform", "inform")) {
  known <- if (j == "uninform") "No" else "Yes"
  add("Main result", "Employer may see answer", "Adults, wave 1", known,
      pick(main_long, "t_selfpro", j))
  add("Main result", "All studies combined", "Adults, all studies", known,
      pick(main_long, "allself", j))
}

## 2. Nobody else sees the answer ---------------------------------------------
for (j in c("uninform", "inform")) {
  known <- if (j == "uninform") "No" else "Yes"
  add("Private vs. employer", "Answer stays private", "Adults, wave 1", known,
      pick(main_long, "t_private", j))
}
# Our extension: Female x Self-Promotion in wave 1 (Self-Promotion + Private)
w1 <- main_long[which((main_long$t_selfpro == 1 | main_long$t_private == 1) &
                      main_long$uninform == 1), ]
w1$t_selfpro[is.na(w1$t_selfpro)] <- 0
w1$femaleXt_selfpro <- w1$female * w1$t_selfpro
xi <- c("female", "t_selfpro", "femaleXt_selfpro")
add("Private vs. employer", "Change in gap: employer vs. private (ours)",
    "Adults, wave 1", "No", w1, x = xi, keep = "femaleXt_selfpro")

## 3. Accounting for more differences (pooled sample, score unknown) --------
L <- pick(main_long, "allself", "uninform")
versions <- c("t_selfpro", "t_risky", "t_private", "t_private2", "t_norms2",
              "t_private3", "t_imm3", "t_imm4", "t_private5")
L$version <- factor(apply(L[versions], 1, function(r) versions[which(r == 1)[1]]))
vd <- model.matrix(~ version, L)[, -1, drop = FALSE]
colnames(vd) <- make.names(colnames(vd)); L <- cbind(L, vd)
demo <- c("age", "educ_num", "feel_repub")
add("More controls", "Not comparing equal scores", "Adults, all studies", "No",
    L, fe = FALSE)
add("More controls", "+ age, education, politics", "Adults, all studies", "No",
    L, x = c("female", demo))
add("More controls", "+ study version (ours)", "Adults, all studies", "No",
    L, x = c("female", colnames(vd)))
add("More controls", "+ believed score (bad control)", "Adults, all studies", "No",
    L, x = c("female", "belief"))
add("More controls", "Without low scorers (<6)", "Adults, all studies", "No",
    L[L$num_correct >= 6, ])

## 4. Other tasks and ages -----------------------------------------------------
for (j in c("uninform", "inform")) {
  known <- if (j == "uninform") "No" else "Yes"
  add("Other tasks and ages", "Verbal test", "Adults, wave 5", known,
      pick(main_long, "t_verbal5", j))
  for (g in 6:12)
    add("Other tasks and ages", "Math test", paste0("Pupils, grade ", g),
        known, youth[which(youth[[j]] == 1 & youth$grade == g), ])
}

res <- do.call(rbind, rows)
res$p <- 2 * pnorm(-abs(res$est / res$se))
res$key <- names(outcomes)[match(res$outcome, outcomes)]
write.csv(transform(res[, c("group", "spec", "sample", "known", "key", "est", "se", "p", "N")],
                    est = round(est, 3), se = round(se, 3), p = signif(p, 3)),
          "code/table_data.csv", row.names = FALSE)

# One row per comparison, one column per self-evaluation question
wide <- reshape(res[, c("group", "spec", "sample", "known", "key", "est", "se", "p", "N")],
                idvar = c("group", "spec", "sample", "known"), timevar = "key",
                direction = "wide", sep = ".")
grp_order <- c("Main result", "Private vs. employer", "More controls", "Other tasks and ages")
wide <- wide[order(match(wide$group, grp_order)), ]
tab <- data.frame(
  `Question`          = factor(wide$group, grp_order),
  `Version`           = wide$spec,
  `Who`               = factor(wide$sample, unique(wide$sample)),
  `Knew score?`       = factor(wide$known),
  `"I did well"`        = round(wide$est.perf_, 1),
  `"I would apply"`     = round(wide$est.apply_, 1),
  `"I would succeed"`  = round(wide$est.succeed_, 1),
  `People`            = wide$N.perf_,
  # hidden helper columns for tooltips and colouring (8-13)
  se1 = wide$se.perf_, se2 = wide$se.apply_, se3 = wide$se.succeed_,
  p1 = wide$p.perf_, p2 = wide$p.apply_, p3 = wide$p.succeed_,
  check.names = FALSE)

# Gap cells: bold if clearly different from zero (5% level), grey otherwise;
# hover shows the 95% confidence interval in plain words.
gap_render <- function(k) JS(sprintf("
  function(data, type, row) {
    if (type !== 'display') return data;
    var se = row[%d], p = row[%d];
    var lo = (data - 1.96*se).toFixed(1), hi = (data + 1.96*se).toFixed(1);
    var sig = p < 0.05;
    var tip = '95%% confidence interval: ' + lo + ' to ' + hi +
              (sig ? ' (clearly different from 0)' : ' (not clearly different from 0)');
    var txt = (data > 0 ? '+' : '') + data.toFixed(1) + (sig ? '' : '<sup>1</sup>');
    return '<span title=\"' + tip + '\" class=\"' + (sig ? 'gap-sig' : 'gap-ns') + '\">' + txt + '</span>';
  }", 7 + k, 10 + k))

dt <- datatable(
  tab, rownames = FALSE, filter = "top", class = "compact hover",
  caption = htmltools::tags$caption(
    style = "caption-side: bottom; text-align: left; color: #5b6475; font-size: 12px; padding-top: 6px;",
    "Each number: how many points (0-100) women rate themselves above (+) or below (-) men with the ",
    "same test score. Hover over a number for its 95% confidence interval. ",
    htmltools::tags$sup("1"), " Grey: not clearly different from zero (5% level). ",
    "(ours) = our own extension, not in the paper."),
  options = list(
    dom = "tip", pageLength = 10, ordering = TRUE, autoWidth = FALSE,
    columnDefs = list(
      list(visible = FALSE, targets = 8:13),
      list(searchable = FALSE, targets = 4:13),
      list(className = "dt-right gap", targets = 4:6),
      list(render = gap_render(1), targets = 4),
      list(render = gap_render(2), targets = 5),
      list(render = gap_render(3), targets = 6)),
    language = list(info = "Rows _START_-_END_ of _TOTAL_",
                    infoFiltered = "(filtered from _MAX_)")
  )
)

css <- htmltools::tags$style(htmltools::HTML("
  body { font: 12.5px/1.35 system-ui, -apple-system, Segoe UI, Roboto, sans-serif;
         color: #1d2433; margin: 0; padding: 6px 10px; background: #fff; }
  table.dataTable thead th { font-weight: 600; font-size: 12.5px; vertical-align: bottom;
         border-bottom: 1px solid #c9ced8 !important; }
  table.dataTable thead tr:nth-child(2) td { padding: 2px 4px 6px; }
  table.dataTable thead tr:nth-child(2) td:nth-child(n+5) > * { display: none; }
  table.dataTable thead th { padding: 4px 6px !important; }
  table.dataTable thead input { width: 100%; }
  table.dataTable td { padding: 6px 6px; white-space: nowrap; }
  table.dataTable td:nth-child(2) { white-space: normal; min-width: 150px; }
  table.dataTable td:first-child { color: #2f5d8a; font-weight: 600; }
  .gap-sig { font-weight: 700; color: #1d2433; cursor: help; }
  .gap-ns { color: #9aa1ad; cursor: help; }
  .dataTables_info, .dataTables_paginate { font-size: 12px; color: #5b6475; }
  table.dataTable thead input, table.dataTable thead select { font-size: 12px; }
"))
dt <- htmlwidgets::prependContent(dt, css)
dt$sizingPolicy$browser$fill <- TRUE

saveWidget(dt, "table.html", selfcontained = TRUE,
           title = "How big is the gap, and does it go away?")
unlink("table_files", recursive = TRUE)
message("Saved table.html (", nrow(tab), " rows)")

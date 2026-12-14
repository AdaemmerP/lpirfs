# The two applications of LP-DiD in Dube, Girardi, Jorda and Taylor (2025,
# Journal of Applied Econometrics 40(7), 741-758) with lp():
#
#   Figure 3  banking deregulation and the labor share of US states: the
#             effects of interstate banking and of interstate branching, each
#             in four specifications (A)-(D), h = -9, ..., 9
#   Figure 4  democracy and GDP (data of Acemoglu, Naidu, Restrepo and
#             Robinson 2019), four panels, h = -20, ..., 30
#
# Two references: the regressions of figure_3.do and figure_4.do written in
# R, with fixest::feols() and, for the regression adjustment of Figure 4,
# panel 4, the influence function of Stata's `teffects ra` (robust
# standard errors); and the published figures, read from the vector paths
# of Figure_3.pdf and Figure_4.pdf in the replication package. The data,
# do-files and PDFs come from the authors' replication package (JAE Data
# Archive, doi:10.15456/jae.2025155.1159719289); they are not part of
# lpirfs. Give the folder `dgjt_replication_package`:
#
#   Rscript data-raw/make_lpdid_apps.R <path to dgjt_replication_package>
#
# from the package root. Writes tests/testthat/fixtures/lpdid_apps.rds, a
# list with
#   fig3, fig4   lp() (estimate, std.error, conf.low, conf.high at 95%), the
#                R version of the do-file (ref_estimate, ref_std.error) and
#                the published figure (pdf_estimate, pdf_std.error)
#
# In figure_3.do, specification (B) at h = 0 also controls for the change
# of the other reform in t + 1 (the leads F(1/h) of Stata with h = 0 give
# F1 and L0). lp() has no lead at h = 0; the figure's value comes from a
# separate call with that change in `contemporaneous` (row spec "B, h = 0
# as published").
#
# The figures do not show the scale of their coordinates. The scale maps
# the estimates of specification (A) (Figure 3) and of panel 1 (Figure 4)
# onto the paths by least squares; with it, all other lines are compared.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
fixest::setFixest_nthreads(1)
fixest::setFixest_notes(FALSE)
args <- commandArgs(TRUE)
if (length(args) != 1) stop("give the path of dgjt_replication_package")
processed <- file.path(args[1], "processed")
results <- file.path(args[1], "results")

# Value of v in period year + k of the same unit, by matching the periods.
at <- function(d, v, k, id, time) {
  d[[v]][match(paste(d[[id]], d[[time]] + k), paste(d[[id]], d[[time]]))]
}

tidy95 <- function(fit) {
  out <- tidy(fit, conf.level = 0.95)
  out[!is.na(out$h), c("h", "estimate", "std.error", "conf.low", "conf.high")]
}

# Paths of the first content stream of a PDF made by Stata: operator,
# stroke and fill colours, and points, for the paths drawn in the plot
# region (scale 0.0135 of Stata's coordinates).
pdf_paths <- function(file) {
  b <- readBin(file, "raw", file.size(file))
  i0 <- grepRaw("stream\n", b)[1] + nchar("stream\n")
  i1 <- grepRaw("endstream", b)[1] - 1
  s <- b[i0:i1]
  while (s[length(s)] %in% as.raw(c(10, 13))) s <- s[-length(s)]
  text <- iconv(rawToChar(memDecompress(s, "gzip")), from = "latin1", to = "UTF-8")
  tokens <- strsplit(text, "[[:space:]]+")[[1]]
  is_num <- grepl("^-?[0-9]*\\.?[0-9]+$", tokens)
  value <- suppressWarnings(as.numeric(tokens))
  stack <- numeric(0)
  stroke <- fill <- ""
  cm <- NULL
  pts <- list()
  out <- list()
  top <- function(k) utils::tail(stack, k)
  colour <- function(x) paste(sprintf("%.3f", x), collapse = "/")
  for (i in seq_along(tokens)) {
    if (is_num[i]) {
      stack <- c(stack, value[i])
      next
    }
    t <- tokens[i]
    if (t == "SC") stroke <- colour(top(3))
    else if (t == "sc") fill <- colour(top(3))
    else if (t == "cm") cm <- top(6)
    else if (t %in% c("m", "l")) pts[[length(pts) + 1]] <- top(2)
    else if (t == "c") {
      z <- top(6)
      pts <- c(pts, list(z[5:6], z[3:4], z[1:2]))
    } else if (t %in% c("S", "f", "B", "b", "s", "n", "f*")) {
      if (length(pts) > 0 && !is.null(cm) && cm[1] == 0.0135) {
        m <- do.call(rbind, pts)
        out[[length(out) + 1]] <- list(
          op = t, col = if (t %in% c("S", "s")) stroke else fill,
          x = m[, 1], y = m[, 2]
        )
      }
      pts <- list()
    }
    stack <- numeric(0)
  }
  out
}

# Figure 3 ---------------------------------------------------------------

bank <- as.data.frame(haven::read_dta(file.path(processed,
                                                "collapsed_lshare_dataset.dta")))
bank <- bank[base::order(bank$statenum, bank$year), ]
reforms <- c("intbanking", "intbranching")
specs <- c("A", "B", "C", "D")
fig3_horizons <- setdiff(-9:9, -1)

fig3_lp <- function(treatment, spec) {
  other <- setdiff(reforms, treatment)
  identify <- if (spec == "B") {
    diff_in_diff(pre = 9, other_treatment = dplyr::all_of(other),
                 other_lags = 4)
  } else {
    diff_in_diff(pre = 9)
  }
  fit <- lp(
    bank,
    outcome = laborsh_private,
    shock = dplyr::all_of(treatment),
    lags = switch(spec, C = 5, D = lag_lengths(4, outcome = 5), 0),
    controls = if (spec == "D") c("grgsp", "corptax", "unionmem"),
    horizons = 9,
    panel = panel(statenum, year, fe = "time"),
    identify = identify
  )
  tidy95(fit)
}

# Specification (B) at h = 0 as in figure_3.do: with the change of the
# other reform in t + 1.
fig3_lp_b0 <- function(treatment) {
  other <- setdiff(reforms, treatment)
  d <- bank
  d$other_lead <- at(d, other, 1, "statenum", "year") - d[[other]]
  fit <- lp(
    d,
    outcome = laborsh_private,
    shock = dplyr::all_of(treatment),
    contemporaneous = other_lead,
    lags = 0,
    horizons = 0,
    panel = panel(statenum, year, fe = "time"),
    identify = diff_in_diff(pre = 0, other_treatment = dplyr::all_of(other),
                            other_lags = 4)
  )
  tidy95(fit)
}

# figure_3.do: reghdfe of the long difference on the change of the reform,
# year effects, clustered by state; controls not yet treated in t + h.
fig3_ref <- function(treatment, spec, h, lead_at_0 = FALSE) {
  other <- setdiff(reforms, treatment)
  d <- bank
  a <- function(v, k) at(d, v, k, "statenum", "year")
  d$dep <- a("laborsh_private", h) - a("laborsh_private", -1)
  d$dD <- d[[treatment]] - a(treatment, -1)
  later <- if (h >= 0) a(treatment, h) else d[[treatment]]
  dO <- d[[other]] - a(other, -1)
  shift_dO <- function(k) {
    d$tmp <- dO
    at(d, "tmp", k, "statenum", "year")
  }
  rhs <- "dD"
  if (spec == "B") {
    leads <- if (h != 0) seq_len(abs(h)) else if (lead_at_0) 1 else integer(0)
    for (j in leads) d[[paste0("oF", j)]] <- shift_dO(j)
    for (j in 0:4) d[[paste0("oL", j)]] <- shift_dO(-j)
    rhs <- c(rhs, sprintf("oF%d", leads), paste0("oL", 0:4))
  }
  if (spec %in% c("C", "D")) {
    for (j in 1:4) {
      d[[paste0("yL", j)]] <- a("laborsh_private", -j)
      d[[paste0("dyL", j)]] <- a("laborsh_private", -j) -
        a("laborsh_private", -j - 1)
    }
    rhs <- c(rhs, paste0("yL", 1:4), paste0("dyL", 1:4))
  }
  if (spec == "D") {
    for (v in c("grgsp", "corptax", "unionmem")) for (j in 1:4) {
      d[[paste0(v, "L", j)]] <- a(v, -j)
    }
    rhs <- c(rhs, paste0(rep(c("grgsp", "corptax", "unionmem"), each = 4),
                         "L", 1:4))
  }
  s <- d[d$dD %in% 1 | later %in% 0, ]
  m <- fixest::feols(stats::as.formula(paste("dep ~", paste(rhs, collapse = " + "),
                                     "| year")), s, vcov = ~statenum)
  c(unname(stats::coef(m)["dD"]), unname(fixest::se(m)["dD"]))
}

fig3 <- list()
for (tr in reforms) for (sp in specs) {
  est <- fig3_lp(tr, sp)
  est <- est[est$h %in% fig3_horizons, ]
  ref <- t(vapply(est$h, function(h) fig3_ref(tr, sp, h), numeric(2)))
  fig3[[length(fig3) + 1]] <- data.frame(treatment = tr, spec = sp, est,
                                         ref_estimate = ref[, 1],
                                         ref_std.error = ref[, 2])
}
for (tr in reforms) {
  est <- fig3_lp_b0(tr)
  ref <- fig3_ref(tr, "B", 0, lead_at_0 = TRUE)
  fig3[[length(fig3) + 1]] <- data.frame(treatment = tr,
                                         spec = "B, h = 0 as published", est,
                                         ref_estimate = ref[1],
                                         ref_std.error = ref[2])
}
fig3 <- do.call(rbind, fig3)

# Published Figure 3: confidence intervals as vertical bars of length
# 2 x 1.96 se around the estimate, one colour per specification, the
# banking reform on the left. (B) at h = 0 is drawn from the regression with
# the lead.
paths <- pdf_paths(file.path(results, "Figure_3.pdf"))
bars <- do.call(rbind, lapply(paths, function(p) {
  if (p$op != "S" || length(p$x) != 2 || p$x[1] != p$x[2]) return(NULL)
  data.frame(col = p$col, x = p$x[1], centre = mean(p$y),
             length = abs(diff(p$y)))
}))
bars <- bars[bars$length < 13000, ]
colours <- c(A = "0.000/0.000/0.000", B = "0.000/0.000/1.000",
             C = "1.000/0.000/0.000", D = "0.000/0.502/0.000")
xmid <- stats::median(bars$x)
fig3$pdf_centre <- fig3$pdf_length <- NA_real_
for (tr in reforms) for (sp in specs) {
  b <- bars[bars$col == colours[[sp]], ]
  b <- if (tr == "intbanking") b[b$x < xmid, ] else b[b$x >= xmid, ]
  b <- b[base::order(b$x), ]
  stopifnot(nrow(b) == length(fig3_horizons))
  rows <- which(fig3$treatment == tr & fig3$spec == sp)
  if (sp == "B") {
    h0 <- which(fig3$treatment == tr & fig3$spec == "B, h = 0 as published")
    k <- which(fig3_horizons == 0)
    fig3$pdf_centre[h0] <- b$centre[k]
    fig3$pdf_length[h0] <- b$length[k]
    b <- b[-k, ]
    rows <- rows[fig3$h[rows] != 0]
  }
  fig3$pdf_centre[rows] <- b$centre
  fig3$pdf_length[rows] <- b$length
}
fig3$pdf_estimate <- fig3$pdf_std.error <- NA_real_
for (tr in reforms) {
  k <- fig3$treatment == tr
  cal <- stats::lm(pdf_centre ~ estimate, fig3[k & fig3$spec == "A", ])
  slope <- stats::coef(cal)[[2]]
  fig3$pdf_estimate[k] <- (fig3$pdf_centre[k] - stats::coef(cal)[[1]]) / slope
  fig3$pdf_std.error[k] <- fig3$pdf_length[k] / abs(slope) / (2 * 1.96)
}
fig3$pdf_centre <- fig3$pdf_length <- NULL

# Figure 4 ---------------------------------------------------------------

ddcg <- as.data.frame(haven::read_dta(file.path(processed,
                                                "lpdid_ddcg_dataset.dta")))
ddcg <- ddcg[base::order(ddcg$wbcode2, ddcg$year),
             c("wbcode2", "year", "y", "dem")]
fig4_horizons <- setdiff(-20:30, -1)

fig4_identify <- list(
  diff_in_diff(pre = 20, stable_after = 0, control = "untreated",
               future = "none"),
  diff_in_diff(pre = 20, stable_after = 20, control = "untreated",
               future = "none", unknown_history = "clean"),
  diff_in_diff(pre = 20, stable_after = 20, control = "untreated",
               future = "controls", unknown_history = "clean"),
  diff_in_diff(pre = 20, stable_after = 20, control = "untreated",
               future = "none", unknown_history = "clean",
               weights = "equal")
)

fig4_lp <- function(panel_no) {
  fit <- suppressMessages(lp(
    ddcg,
    outcome = y,
    shock = dem,
    lags = 4,
    horizons = 30,
    panel = panel(wbcode2, year, fe = "time"),
    identify = fig4_identify[[panel_no]],
    vcov = if (panel_no == 4) "HC0" else "cluster"
  ))
  tidy95(fit)
}

# figure_4.do: the sample conditions as indicators; a missing change of
# the democracy indicator counts as clean in panels 2-4.
fig4_data <- function() {
  d <- ddcg
  a <- function(v, k) at(d, v, k, "wbcode2", "year")
  d$dD <- d$dem - a("dem", -1)
  for (k in 1:4) d[[paste0("yL", k)]] <- a("y", -k)
  d$tdemoc <- ifelse(d$dem == 1 & a("dem", -1) == 0, 1,
                     ifelse(d$dem == 0 & a("dem", -1) == 0, 0, NA))
  clean <- function(x) is.na(x) | abs(x) != 1
  d$c0 <- Reduce(`&`, lapply(1:20, function(k) clean(a("dD", -k))))
  cc <- list(d$c0)
  for (j in 1:30) cc[[j + 1]] <- cc[[j]] & clean(a("dD", j))
  cm <- list(d$c0)
  for (j in 2:20) {
    d$tmp <- cm[[j - 1]]
    cm[[j]] <- cm[[j - 1]] & (at(d, "tmp", -1, "wbcode2", "year") %in% TRUE)
  }
  d$tmp <- NULL
  list(d = d, cc = cc, cm = cm)
}

fig4_ref <- function(panel_no, h, prep) {
  d <- prep$d
  d$dep <- at(d, "y", h, "wbcode2", "year") - d$yL1
  rows <- if (panel_no == 1) {
    !is.na(d$tdemoc)
  } else if (h < 0) {
    !is.na(d$tdemoc) & prep$cm[[-h]]
  } else if (panel_no == 3) {
    (d$tdemoc %in% 1 & d$c0) | (d$tdemoc %in% 0 & prep$cc[[h + 1]])
  } else {
    !is.na(d$tdemoc) & d$c0
  }
  s <- d[rows, ]
  s <- s[stats::complete.cases(s[c("dep", paste0("yL", 1:4))]), ]
  if (panel_no < 4) {
    m <- fixest::feols(dep ~ tdemoc + yL1 + yL2 + yL3 + yL4 | year, s,
               vcov = ~wbcode2)
    return(c(unname(stats::coef(m)["tdemoc"]), unname(fixest::se(m)["tdemoc"])))
  }
  # teffects ra, atet, robust: outcome models for treated and controls on
  # the lags and year effects; the influence function of the treated
  # includes the estimation of their own model, that of the controls the
  # estimation of the controls' model (Wooldridge 2010, Section 21.3).
  X <- stats::model.matrix(~ yL1 + yL2 + yL3 + yL4 + factor(year), s)
  treated <- s$tdemoc == 1
  n1 <- sum(treated)
  part <- function(g) {
    m <- stats::lm.fit(X[g, , drop = FALSE], s$dep[g])
    keep <- !is.na(m$coefficients)
    b <- m$coefficients
    b[!keep] <- 0
    list(b = b, keep = keep, e = m$residuals,
         A = crossprod(X[g, keep, drop = FALSE]))
  }
  m1 <- part(treated)
  m0 <- part(!treated)
  xbar <- colMeans(X[treated, , drop = FALSE])
  tau <- drop(X[treated, ] %*% (m1$b - m0$b))
  att <- mean(tau)
  w1 <- n1 * drop(X[treated, m1$keep] %*% solve(m1$A, xbar[m1$keep]))
  w0 <- n1 * drop(X[!treated, m0$keep] %*% solve(m0$A, xbar[m0$keep]))
  psi <- c((tau - att + w1 * m1$e) / n1, -w0 * m0$e / n1)
  c(att, sqrt(sum(psi^2)))
}

prep <- fig4_data()
fig4 <- do.call(rbind, lapply(1:4, function(k) {
  est <- fig4_lp(k)
  est <- est[est$h %in% fig4_horizons, ]
  ref <- t(vapply(est$h, function(h) {
    # The four lags of the outcome reproduce y[t + h] - y[t - 1] at
    # h = -4, ..., -2; regress only where the panel has information.
    if (k == 4 && h %in% -4:-2) return(c(0, 0))
    fig4_ref(k, h, prep)
  }, numeric(2)))
  data.frame(panel = k, est, ref_estimate = ref[, 1], ref_std.error = ref[, 2])
}))

# Published Figure 4: one line of 51 points per panel (h = -20, ..., 30,
# with 0 at h = -1) and a 95% band as a polygon of 105 points, outlined
# and filled; the outline is used.
paths <- pdf_paths(file.path(results, "Figure_4.pdf"))
lines <- Filter(function(p) p$op == "S" && length(p$y) == 51, paths)
bands <- Filter(function(p) p$op == "S" && length(p$y) == 105, paths)
stopifnot(length(lines) == 4, length(bands) == 4)
pdf4 <- do.call(rbind, lapply(1:4, function(k) {
  data.frame(panel = k, h = -20:30, line = lines[[k]]$y,
             upper = bands[[k]]$y[2:52], lower = rev(bands[[k]]$y[53:103]))
}))
pdf4$zero <- pdf4$line[pdf4$h == -1][pdf4$panel]
fig4 <- merge(fig4, pdf4)
cal <- stats::lm(I(line - zero) ~ 0 + estimate, fig4[fig4$panel == 1, ])
slope <- stats::coef(cal)[[1]]
fig4$pdf_estimate <- (fig4$line - fig4$zero) / slope
fig4$pdf_std.error <- abs(fig4$lower - fig4$upper) / abs(slope) / (2 * 1.96)
fig4 <- fig4[base::order(fig4$panel, fig4$h),
             setdiff(names(fig4), c("line", "upper", "lower", "zero"))]
rownames(fig4) <- NULL

summarise <- function(x, by) {
  rel <- function(a, b) abs(a - b) / pmax(abs(b), 1e-12)
  # Horizons that are zero by construction compare 0 with rounding noise.
  nz <- abs(x$ref_std.error) > 1e-10
  stats::aggregate(
    cbind(ref_estimate = rel(x$estimate, x$ref_estimate)[nz],
          ref_std.error = rel(x$std.error, x$ref_std.error)[nz],
          pdf_estimate = abs(x$estimate - x$pdf_estimate)[nz],
          pdf_std.error = abs(x$std.error - x$pdf_std.error)[nz]) ~ group,
    data.frame(group = by[nz]), max)
}
print(summarise(fig3, paste(fig3$treatment, fig3$spec)))
print(summarise(fig4, fig4$panel))

saveRDS(list(fig3 = fig3, fig4 = fig4),
        "tests/testthat/fixtures/lpdid_apps.rds", version = 2)

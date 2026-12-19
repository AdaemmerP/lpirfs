# The call graph of lp() in the article "Why lpirfs 1.0?".
#
# The figure is written as SVG by hand, so that it stays sharp at any size
# and needs no plotting package; the PNG is a high-resolution copy for
# slides and screens that do not show SVG.
#
# Needs Inkscape for the PNG. Run from the package root:
#   Rscript data-raw/make_call_graph.R
# Writes vignettes/articles/lpirfs-lp-call-graph.svg and .png.

out <- "vignettes/articles/lpirfs-lp-call-graph"
width <- 1120
height <- 1640
font <- "Helvetica, Arial, 'Liberation Sans', sans-serif"

# Fill, border, title and subtitle colours: the shades differ in lightness
# and the legend and the labels repeat what the colours say.
kinds <- list(
  plain  = c("#F0F0F0", "#6E6E6E", "#1F1F1F", "#4F4F4F"),
  s7     = c("#EEEDFE", "#5B50C4", "#352C86", "#4A3FB0"),
  ident  = c("#E1F5EE", "#178A66", "#084F3B", "#0B6B4F"),
  cpp    = c("#FBECE6", "#B8502F", "#712410", "#943A1B")
)

svg <- character(0)
add <- function(...) svg <<- c(svg, sprintf(...))
escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  gsub("<", "&lt;", x, fixed = TRUE)
}

text <- function(x, y, label, size = 17, fill = "#4F4F4F", anchor = "middle",
                 weight = "normal") {
  add('<text x="%g" y="%g" font-size="%g" fill="%s" text-anchor="%s" font-weight="%s">%s</text>',
      x, y, size, fill, anchor, weight, escape(label))
}

# A box centred at cx with its top at y
box <- function(cx, y, w, title, sub, kind = "plain") {
  col <- kinds[[kind]]
  h <- 46 + 21 * length(sub)
  add('<rect x="%g" y="%g" width="%g" height="%g" rx="10" fill="%s" stroke="%s" stroke-width="1.3"/>',
      cx - w / 2, y, w, h, col[1], col[2])
  text(cx, y + 29, title, 20, col[3], weight = "bold")
  for (i in seq_along(sub)) text(cx, y + 32 + 21 * i, sub[i], 16, col[4])
}

# An arrow through the points x, y
arrow <- function(x, y) {
  add('<polyline points="%s" fill="none" stroke="#6E6E6E" stroke-width="2.2" marker-end="url(#head)"/>',
      paste(x, y, sep = ",", collapse = " "))
}
down <- function(x, from, to) arrow(c(x, x), c(from, to))
# Down, across and down again, bending at height `mid`
elbow <- function(x0, x1, from, mid, to) {
  arrow(c(x0, x0, x1, x1), c(from, mid, mid, to))
}

add('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d" font-family="%s" role="img" aria-labelledby="title desc">',
    width, height, width, height, font)
add('<title id="title">Call graph of lp()</title>')
add('<desc id="desc">%s</desc>', paste(
  "lp() calls resolve_spec() and estimate_lp(). estimate_lp() builds the",
  "regressors once, estimates one regression and its variance per horizon,",
  "combines the horizons and adds sup-t or bootstrap bands if requested."))
add('<defs><marker id="head" viewBox="0 0 10 10" refX="8.5" refY="5" markerWidth="5.5" markerHeight="5.5" orient="auto"><path d="M1,1 L9,5 L1,9" fill="none" stroke="#6E6E6E" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"/></marker></defs>')
add('<rect width="%d" height="%d" fill="#FFFFFF"/>', width, height)

mid <- 560
w <- 400

# Before the loop
box(mid, 20, w, "lp()", "R/lp.R · captures the arguments")
down(mid, 87, 117)
box(mid, 120, w, "resolve_spec()", "R/spec.R · checks, builds the specification")
down(mid, 187, 217)
box(mid, 220, w, "estimate_lp()", "R/lp.R · runs the steps below")
arrow(c(360, 313), c(253, 253))
box(170, 220, 280, "shock_matrix()",
    c("R/identify.R", "recursive(method = \"jorda\")"))
arrow(c(760, 807), c(253, 253))
box(950, 220, 280, "estimate_did()",
    c("R/did.R · diff_in_diff()", "own loop over h, same generics",
      "for estimate and variance;", "no lp_combine()"))
down(mid, 287, 317)
box(mid, 320, w, "design_frames()", "R/design.R · builds X (and Z) once")
down(mid, 387, 457)

# The loop over horizons
add('<rect x="30" y="412" width="1060" height="588" rx="16" fill="none" stroke="#8A8A8A" stroke-width="1.5" stroke-dasharray="9 7"/>')
text(52, 443, "Loop over h = 0, 1, …, H", 18, anchor = "start")
box(mid, 460, w, "build_designs()", "R/design.R · Y at t + h, drops incomplete rows")
down(mid, 527, 557)
box(mid, 560, w, "absorb_fixed_effects()", "R/demean.R · panels only")
down(mid, 627, 657)
box(mid, 660, w, "lp_estimate() → fit_design()", "R/generics.R → R/estimate.R", "s7")
elbow(470, 210, 727, 745, 767)
down(mid, 727, 767)
elbow(650, 910, 727, 745, 767)
box(210, 770, 310, "fit_nested()", "recursive(), the default method", "ident")
box(mid, 770, 310, "fit_2sls()", "iv()", "ident")
box(910, 770, 310, "fit_ols_qr(), fit_ols_chol()",
    "observed shock, \"jorda\"", "ident")
elbow(210, 470, 837, 855, 877)
down(mid, 837, 877)
elbow(910, 650, 837, 855, 877)
box(mid, 880, w, "lp_variance()", "R/generics.R → R/inference.R", "s7")
arrow(c(760, 822), c(913, 913))
box(950, 880, 250, "nw_meat()", "src/nw_meat.cpp", "cpp")
text(950, 973, "\"NW\" and \"DK\" only", 16)

# After the loop
down(mid, 947, 1037)
box(mid, 1040, w, "lp_combine()", "R/generics.R · bias correction, smoothing", "s7")
text(782, 1066, "then one of four,", 16, anchor = "start")
text(782, 1087, "by bands and inference", 16, anchor = "start")

cols <- c(150, 423, 697, 970)
wb <- 246
elbow(430, cols[1], 1107, 1121, 1157)
elbow(520, cols[2], 1107, 1138, 1157)
elbow(600, cols[3], 1107, 1138, 1157)
elbow(690, cols[4], 1107, 1121, 1157)
box(cols[1], 1160, wb, "No further step", c("pointwise bands", "the default"))
box(cols[2], 1160, wb, "supt_critical()", c("R/joint.R", "sup-t bands"))
box(cols[3], 1160, wb, "boot_inference()", c("R/bootstrap.R", "time-series bootstrap"))
box(cols[4], 1160, wb, "wild_inference()", c("R/wild.R", "panel bootstrap"))
for (i in 2:4) down(cols[i], 1248, 1287)
box(cols[2], 1290, wb, "nw_meat()",
    c("src/nw_meat.cpp", "not for clustered errors"), "cpp")
box(cols[3], 1290, wb, "lp_boot_cpp()",
    c("src/lp_boot.cpp", "repeats the estimation"), "cpp")
box(cols[4], 1290, wb, "wild_boot_cpp()",
    c("src/wild_boot.cpp", "works on cluster sums"), "cpp")
elbow(cols[1], 430, 1248, 1420, 1457)
elbow(cols[2], 520, 1378, 1400, 1457)
elbow(cols[3], 600, 1378, 1400, 1457)
elbow(cols[4], 690, 1378, 1420, 1457)
box(mid, 1460, w, "Fit object", "R/methods.R, R/plot.R")

# Legend
key <- function(x, kind, label) {
  add('<rect x="%g" y="1574" width="22" height="22" rx="5" fill="%s" stroke="%s" stroke-width="1.3"/>',
      x, kinds[[kind]][1], kinds[[kind]][2])
  text(x + 32, 1591, label, 17, anchor = "start")
}
key(130, "plain", "Plain R function")
key(350, "s7", "S7 generic")
key(530, "ident", "Chosen by identification")
key(810, "cpp", "C++")
add("</svg>")

writeLines(svg, paste0(out, ".svg"), useBytes = TRUE)

# Three times the size of the SVG
status <- system2("inkscape", c(
  paste0(out, ".svg"), "--export-type=png",
  paste0("--export-filename=", out, ".png"),
  paste0("--export-width=", 3 * width)
))
if (status != 0) stop("Inkscape could not write the PNG.")

# The hex logo of lpirfs: an impulse response with nested 68% and 90% bands,
# the default levels of lp(), in the Okabe-Ito colours of autoplot().
#
# The hexagon follows the sticker standard (pointy top, 1.73 x 2 inches;
# github.com/terinjokes/StickersStandard) and is drawn with ggplot2 alone.
# The name is set in JetBrains Mono (SIL Open Font License), whose tailed
# lowercase "l" keeps "lpirfs" from reading as "Ipirfs".
#
# Needs ragg and the font JetBrains Mono. Run from the package root:
#   Rscript data-raw/make_logo.R [directory for the print version]
# Writes man/figures/logo.png and, if a directory is given, logo.pdf with
# the font embedded, for printing stickers.

library(ggplot2)

font <- "JetBrains Mono"
if (!font %in% systemfonts::system_fonts()$family) {
  stop("The font ", font, " is not installed.")
}

navy <- "#0B2A3F"
sky <- "#56B4E9"
orange <- "#E69F00"

hexagon <- function(r = 1) {
  a <- seq(90, 450, by = 60) * pi / 180
  data.frame(x = r * cos(a), y = r * sin(a))
}

# A hump-shaped response over horizons 0 to 20 with bands that widen with
# the horizon, mapped into the upper part of the hexagon
h <- 0:20
response <- 1.6 * (h / 5) * exp(1 - h / 5) - 0.25 * (h / 20)^2
se <- 0.10 + 0.012 * h
to_x <- function(h) -0.62 + 1.24 * h / 20
to_y <- function(v) 0.02 + 0.33 * v
irf <- data.frame(
  x = to_x(h),
  y = to_y(response),
  low90 = to_y(response - qnorm(0.95) * se),
  high90 = to_y(response + qnorm(0.95) * se),
  low68 = to_y(response - qnorm(0.84) * se),
  high68 = to_y(response + qnorm(0.84) * se)
)

logo <- ggplot() +
  geom_polygon(data = hexagon(), aes(x, y), fill = navy, colour = sky,
               linewidth = 1.3) +
  annotate("segment", x = -0.70, xend = 0.70, y = to_y(0), yend = to_y(0),
           colour = "white", alpha = 0.35, linewidth = 0.3, linetype = "22") +
  geom_ribbon(data = irf, aes(x, ymin = low90, ymax = high90), fill = sky,
              alpha = 0.30) +
  geom_ribbon(data = irf, aes(x, ymin = low68, ymax = high68), fill = sky,
              alpha = 0.45) +
  geom_line(data = irf, aes(x, y), colour = orange, linewidth = 0.95,
            lineend = "round") +
  annotate("text", x = 0, y = -0.52, label = "lpirfs", colour = "white",
           family = font, fontface = "bold", size = 7.6) +
  coord_fixed(xlim = c(-0.87, 0.87), ylim = c(-1, 1), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        plot.margin = margin(0, 0, 0, 0))

# 600 dpi gives 1038 x 1200 pixels, sharp on high-resolution screens when
# the README and the site scale it down; pkgdown derives the favicons from it.
ggsave("man/figures/logo.png", logo, width = 1.73, height = 2, dpi = 600,
       bg = "transparent", device = ragg::agg_png)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 1) {
  ggsave(file.path(args[1], "logo.pdf"), logo, width = 1.73, height = 2,
         bg = "transparent", device = grDevices::cairo_pdf)
}

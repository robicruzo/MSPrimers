suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(ggforce)
  library(patchwork)
})

ink   <- "#1d4e7e"
rust  <- "#9a3b2a"
sage  <- "#3f8a5a"
gold  <- "#c08a1e"
grey  <- "grey55"

theme_set(
  theme_minimal(base_size = 12, base_family = "serif") +
    theme(panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold", size = 12),
          plot.subtitle = element_text(colour = "grey35"),
          strip.text = element_text(face = "bold"))
)

# Probability mass function as lollipop/bar chart
pmf_plot <- function(y, p, title = NULL, xlab = "y", highlight = NULL, fill = ink) {
  d <- data.frame(y = y, p = p)
  d$hl <- if (is.null(highlight)) FALSE else d$y %in% highlight
  ggplot(d, aes(y, p, fill = hl)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    scale_fill_manual(values = c(`FALSE` = fill, `TRUE` = gold)) +
    scale_x_continuous(breaks = y) +
    labs(x = xlab, y = "p(y)", title = title)
}

# Step-function CDF for a discrete distribution
cdf_plot <- function(y, p, title = NULL, xlab = "y", pad = 1) {
  Fy <- cumsum(p)
  xs <- c(min(y) - pad, y, max(y) + pad)
  seg <- data.frame(x = xs[-length(xs)], xend = xs[-1], F = c(0, Fy))
  pts <- data.frame(y = y, F = Fy, Fprev = c(0, head(Fy, -1)))
  ggplot() +
    geom_segment(data = seg, aes(x = x, xend = xend, y = F, yend = F), colour = ink, linewidth = 0.9) +
    geom_point(data = pts, aes(y, F), colour = ink, size = 2.6) +
    geom_point(data = pts, aes(y, Fprev), shape = 21, fill = "white", colour = ink, size = 2.6) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    scale_x_continuous(breaks = y) +
    labs(x = xlab, y = "F(y)", title = title)
}

# Two-set Venn diagram with a chosen region shaded.
# region: one of "A", "B", "AB", "AorB", "Ac", "AnotB", "BnotA", "neither", "none"
venn2 <- function(region = "none", title = NULL, labA = "A", labB = "B") {
  n <- 400
  gx <- seq(-2.4, 2.4, length.out = n); gy <- seq(-1.6, 1.6, length.out = n)
  g <- expand.grid(x = gx, y = gy)
  inA <- (g$x + 0.55)^2 + g$y^2 <= 1
  inB <- (g$x - 0.55)^2 + g$y^2 <= 1
  keep <- switch(region,
    A = inA, B = inB, AB = inA & inB, AorB = inA | inB, Ac = !inA,
    AnotB = inA & !inB, BnotA = inB & !inA, neither = !inA & !inB,
    xor = xor(inA, inB), none = rep(FALSE, nrow(g)))
  ggplot() +
    geom_raster(data = g[keep, ], aes(x, y), fill = ink, alpha = 0.35) +
    annotate("rect", xmin = -2.4, xmax = 2.4, ymin = -1.6, ymax = 1.6,
             fill = NA, colour = "grey30") +
    geom_circle(aes(x0 = c(-0.55, 0.55), y0 = 0, r = 1), colour = "grey20", linewidth = 0.6) +
    annotate("text", x = c(-1.25, 1.25), y = 1.05, label = c(labA, labB),
             family = "serif", fontface = "italic", size = 5) +
    annotate("text", x = 2.2, y = 1.4, label = "S", family = "serif", fontface = "italic", size = 5) +
    coord_fixed(xlim = c(-2.4, 2.4), ylim = c(-1.6, 1.6), expand = FALSE) +
    labs(title = title) +
    theme_void(base_family = "serif") +
    theme(plot.title = element_text(hjust = 0.5, size = 12))
}

# Normal curve with a shaded region between lo and hi (use -Inf / Inf for tails)
norm_area <- function(mu = 0, sd = 1, lo = -Inf, hi = Inf, title = NULL, xlab = "y",
                      marks = NULL, fill = ink, label = TRUE) {
  xs <- seq(mu - 4 * sd, mu + 4 * sd, length.out = 600)
  d <- data.frame(x = xs, f = dnorm(xs, mu, sd))
  sh <- d[d$x >= lo & d$x <= hi, ]
  p <- pnorm(hi, mu, sd) - pnorm(lo, mu, sd)
  g <- ggplot(d, aes(x, f)) +
    geom_area(data = sh, fill = fill, alpha = 0.35) +
    geom_line(colour = "grey20", linewidth = 0.6) +
    labs(x = xlab, y = NULL, title = title) +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
  if (!is.null(marks)) g <- g + scale_x_continuous(breaks = marks)
  if (label) g <- g + annotate("label", x = mu + 2.9 * sd, y = max(d$f) * 0.85,
                               label = sprintf("area = %.4f", p), family = "serif",
                               label.size = 0, fill = "white", size = 3.8)
  g
}

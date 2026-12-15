# Lecture 28 recap (BP example, sample size for 80% power):
# where do qnorm(0.975) = 1.96 and qnorm(0.80) = 0.84 come from?
# Two standard normal curves, each shading the area to the LEFT of the quantile
# (qnorm(p) returns the z with area p to its left).
#
# Run from this folder:  Rscript qnorm_power_80.R

library(ggplot2)

col_null <- "#569BBD"   # same colours as ../../lecture27/figures/power_bp_80pct.R
col_alt  <- "#4D7A1F"

panel <- function(p, col, title) {
  z  <- qnorm(p)
  x  <- seq(-3.5, 3.5, length.out = 1000)
  df <- data.frame(x = x, y = dnorm(x))
  ggplot(df, aes(x, y)) +
    geom_area(data = subset(df, x <= z), fill = col, alpha = 0.45) +
    geom_line(color = col, linewidth = 1) +
    geom_segment(x = z, xend = z, y = 0, yend = dnorm(z) + 0.06,
                 linetype = "dashed", linewidth = 0.7) +
    annotate("text", x = z, y = dnorm(z) + 0.09, size = 5, fontface = "bold",
             label = sprintf("z = %.2f", z)) +
    annotate("text", x = min(z, 0) - 0.9, y = 0.12, size = 5.5, fontface = "bold",
             color = "white", label = sprintf("%g%%", 100 * p)) +
    annotate("text", x = z + 1.1, y = dnorm(z + 0.6) + 0.03, size = 4.5, hjust = 0,
             label = sprintf("%g%%", 100 * (1 - p))) +
    geom_hline(yintercept = 0, linewidth = 0.5) +
    scale_x_continuous(breaks = -3:3, limits = c(-3.5, 3.5)) +
    labs(title = title, x = "z", y = NULL) +
    theme_minimal(base_size = 15) +
    theme(axis.text.y = element_blank(), panel.grid = element_blank(),
          axis.ticks.x = element_line(),
          plot.title = element_text(hjust = 0.5, size = 15))
}

ggsave("qnorm_975.png", panel(0.975, col_null, "qnorm(0.975) = 1.96"),
       width = 5, height = 3, dpi = 300)
ggsave("qnorm_80.png",  panel(0.80,  col_alt,  "qnorm(0.80) = 0.84"),
       width = 5, height = 3, dpi = 300)

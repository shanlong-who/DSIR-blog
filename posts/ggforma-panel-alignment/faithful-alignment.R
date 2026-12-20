# Run in an empty folder with ggforma 0.3.0, ggplot2, lattice and ragg.
# Installation instructions are in the accompanying article.
library(ggplot2)
library(lattice)
library(ggforma)

limits <- c(1, 6)
marks <- c(2, 5)
blue <- palette.colors(palette = "Okabe-Ito")[6]
orange <- palette.colors(palette = "Okabe-Ito")[7]

histogram <- ggplot(faithful, aes(x = eruptions)) +
  geom_histogram(binwidth = 0.2, boundary = 1, fill = blue,
                 colour = "white", linewidth = 0.25) +
  geom_vline(xintercept = marks, colour = orange, linewidth = 0.8) +
  coord_cartesian(xlim = limits) +
  labs(x = NULL, y = "Eruptions") +
  theme_forma(grid = "y")

scatter <- xyplot(
  waiting ~ eruptions, data = faithful, xlim = limits,
  xlab = "Eruption duration (min)", ylab = "Wait (min)",
  panel = function(x, y, ...) {
    panel.xyplot(x, y, pch = 16, col = blue, alpha = 0.6)
    panel.abline(v = marks, col = orange, lwd = 2.3)
  }
)

# First pass. The two panels have the same edges.
before <- ggplus(histogram, scatter, ncol = 1, align = "panel", gap = 2)
first <- save_forma("before.png", before, width = 180, height = 150,
                    dpi = 180, details = TRUE)

x_range <- function(plot) {
  ggplot_build(plot)$layout$panel_params[[1]]$x.range
}
edges <- function(report) {
  forma_layout(report)[, c("engine", "left_mm", "right_mm")]
}
print(edges(first))
print(x_range(histogram))
print(scatter$x.limits)

# How far apart are the two guides at two minutes?
fraction <- function(x, limits) (x - limits[1]) / diff(limits)
bounds <- edges(first)
span <- bounds$right_mm[1] - bounds$left_mm[1]
shift.mm <- span * (fraction(2, x_range(histogram)) -
                    fraction(2, scatter$x.limits))
print(round(shift.mm, 2))

# Second pass. Remove the extra space on the histogram's x scale.
fixed <- histogram + scale_x_continuous(expand = c(0, 0))
after <- ggplus(fixed, scatter, ncol = 1, align = "panel", gap = 2)
last <- save_forma("after.png", after, width = 180, height = 150,
                   dpi = 180, details = TRUE)
print(edges(last))
print(x_range(fixed))

# Failure checks for these two increasing, linear x scales.
for (report in list(first, last)) {
  panel.edges <- edges(report)
  stopifnot(nrow(panel.edges) == 2L,
            abs(diff(panel.edges$left_mm)) < 0.01,
            abs(diff(panel.edges$right_mm)) < 0.01)
}
stopifnot(shift.mm > 0,
          isTRUE(all.equal(x_range(fixed), scatter$x.limits)),
          sum(ggplot_build(fixed)$data[[1]]$count) == nrow(faithful))

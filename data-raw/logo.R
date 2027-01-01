# Draws the whittlr hex sticker: man/figures/logo.png
# Run from the package root, with ragg installed:
#   Rscript data-raw/logo.R
# Many models go in on the left and three come out on the right. The others
# peel away like wood shavings.
library(grid)
navy <- "#0B1F3A"; ink <- "#F8FAFC"; edge <- "#56B4E9"
lit <- c("#E69F00", "#1FC796", "#56B4E9")

w_px <- 1037; h_px <- 1200
ragg::agg_png("man/figures/logo.png", width = w_px, height = h_px, res = 600,
              background = "transparent")
# x runs from 0 to sqrt(3) / 2 and y from 0 to 1, so circles are round
wide <- sqrt(3) / 2
grid.newpage()
pushViewport(viewport(xscale = c(0, wide), yscale = c(0, 1)))
hex <- function(r, fill) {
  ang <- (90 + 60 * 0:5) * pi / 180
  grid.polygon(wide / 2 + r * cos(ang), 0.5 + r * sin(ang),
               default.units = "native", gp = gpar(fill = fill, col = NA))
}
strand <- function(x, y, col, lwd) {
  grid.lines(x, y, default.units = "native",
             gp = gpar(col = col, lwd = lwd, lineend = "round",
                       linejoin = "round"))
}
hex(0.5, edge)
hex(0.47, navy)

# shavings: run right, then curl away from the middle
middle <- 0.615
inside <- 0.47 * wide                             # half the inner width
# where a strand at height y meets the border
start <- function(y) wide / 2 - inside + pmax(0, abs(y - 0.5) - 0.235) * sqrt(3)
far <- 0.600
reach <- far - 0.045 * 0:7
for (i in seq_along(reach)) {
  side <- if (i %% 2) 1 else -1                   # above, below, above, ...
  lane <- ceiling(i / 2)                          # 1 is next to the winners
  y0 <- middle + side * (0.080 + 0.0315 * lane)
  size <- 0.030
  turn <- seq(0, 2.9 * pi, length.out = 200)
  shrink <- size * (1 - 0.72 * turn / max(turn))
  cx <- reach[i]
  cy <- y0 + side * size
  strand(c(start(y0), cx + shrink * sin(turn)),
         c(y0, cy - side * shrink * cos(turn)),
         grDevices::adjustcolor("#8FB3DE", 0.95 - 0.13 * (lane - 1)), 1.5)
}
# the three that are kept
for (i in 1:3) {
  y <- middle + (2 - i) * 0.062
  end <- 0.745
  strand(c(start(y), end), c(y, y), lit[i], 5.2)
  grid.circle(end, y, r = unit(0.0285, "native"), default.units = "native",
              gp = gpar(fill = lit[i], col = navy, lwd = 1.2))
  strand(end + c(-0.0120, -0.0032, 0.0128), y + c(-0.0008, -0.0095, 0.0088),
         navy, 1.9)
}
# the border goes on last, over the ends of the strands
ring <- lapply(c(0.5, 0.47), function(r) {
  ang <- (90 + 60 * 0:5) * pi / 180
  list(x = wide / 2 + r * cos(ang), y = 0.5 + r * sin(ang))
})
grid.path(c(ring[[1]]$x, ring[[2]]$x), c(ring[[1]]$y, ring[[2]]$y),
          id = rep(1:2, each = 6), rule = "evenodd", default.units = "native",
          gp = gpar(fill = edge, col = NA))
popViewport()
grid.text("whittlr", x = 0.5, y = 0.283,
          gp = gpar(col = ink, fontsize = 18, fontface = "bold",
                    fontfamily = "Inter"))
grid.text("screen  \u2022  whittle  \u2022  tune", x = 0.5, y = 0.188,
          gp = gpar(col = edge, fontsize = 5.2, fontfamily = "Inter"))
invisible(dev.off())

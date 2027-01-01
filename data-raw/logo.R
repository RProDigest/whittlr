# Draws the shortlist hex sticker: man/figures/logo.png
# Run from the package root, with shortlist and ragg installed:
#   Rscript data-raw/logo.R
# The bars are real output: every regressor of sklearnR screened on mtcars, with
# bar lengths set by cross-validated R squared. The three best are ticked and
# nine more, spread evenly down the rest of the board, fade into a tail.
library(grid)
library(shortlist)
navy <- "#0B1F3A"; ink <- "#F8FAFC"; edge <- "#56B4E9"
lit <- c("#E69F00", "#1FC796", "#56B4E9")

screen <- LazyRegressor$new(random_state = 42)$fit(mtcars[-1], mtcars$mpg)
r2 <- leaderboard(screen)$r2
r2 <- r2[r2 > 0.1]                                # drop the failures
r2 <- r2[c(1:3, round(seq(5, length(r2), length.out = 9)))]

w_px <- 1037; h_px <- 1200
ragg::agg_png("man/figures/logo.png", width = w_px, height = h_px, res = 600,
              background = "transparent")
# pointy-top regular hexagon filling the canvas (width / height = sqrt(3) / 2)
hex_xy <- function(r) {
  ang <- (90 + 60 * 0:5) * pi / 180
  list(x = 0.5 + r * cos(ang) / (sqrt(3) / 2), y = 0.5 + r * sin(ang))
}
outer <- hex_xy(0.5)
inner <- hex_xy(0.47)
grid.newpage()
grid.polygon(outer$x, outer$y, gp = gpar(fill = edge, col = NA))
grid.polygon(inner$x, inner$y, gp = gpar(fill = navy, col = NA))

# three thick rows, then thinner and closer ones
x0 <- 0.335
x_tick <- 0.245
long <- 0.475 * r2 / max(r2)
y_top <- c(0.768, 0.687, 0.606)
y_rest <- 0.535 - cumsum(c(0, 0.0195 * 0.965^(0:7)))
for (i in 1:9) {
  grid.roundrect(x = x0, y = y_rest[i], width = long[i + 3], height = 0.0095,
                 just = c("left", "centre"), r = unit(0.5, "snpc"),
                 gp = gpar(fill = "#7FA3D1", col = NA,
                           alpha = seq(0.75, 0.22, length.out = 9)[i]))
}
for (i in 1:3) {
  grid.roundrect(x = x0, y = y_top[i], width = long[i], height = 0.050,
                 just = c("left", "centre"), r = unit(0.5, "snpc"),
                 gp = gpar(fill = lit[i], col = NA))
  grid.circle(x = x_tick, y = y_top[i], r = unit(0.0335, "npc"),
              gp = gpar(fill = lit[i], col = NA))
  grid.lines(x_tick + c(-0.0165, -0.0045, 0.0175),
             y_top[i] + c(-0.0015, -0.0120, 0.0105),
             gp = gpar(col = navy, lwd = 2.3, lineend = "round",
                       linejoin = "round"))
}
grid.text("shortlist", x = 0.5, y = 0.283,
          gp = gpar(col = ink, fontsize = 16.5, fontface = "bold",
                    fontfamily = "Inter"))
grid.text("screen  \u2022  shortlist  \u2022  tune", x = 0.5, y = 0.190,
          gp = gpar(col = edge, fontsize = 5.2, fontfamily = "Inter"))
invisible(dev.off())

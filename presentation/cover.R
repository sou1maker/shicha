# Cover illustration. Each curve is one strand on the surface of an hourglass.
# This is a visual motif, not a quantitative diagram.
hourglass <- function(path, width = 2040L) {
  height <- as.integer(width * 1.08)
  grDevices::png(path, width = width, height = height, type = "cairo", bg = "#F6F9F8")
  on.exit(grDevices::dev.off())
  par(mar = rep(0, 4), xaxs = "i", yaxs = "i", lend = "round")
  plot.new()
  plot.window(c(-250, 250), c(-270, 270))
  # Orthographic projection. A variable twist makes the top and bottom
  # read as interlaced streams of the two colours used throughout the talk.
  project <- function(t, a, side) {
    r <- 7 + 154 * sin(pi * t / 2)^1.28
    theta <- a + 1.38 * (1 - t)^1.14 + .24 * sin(2 * pi * t)
    depth <- sin(theta)
    x <- r * cos(theta)
    y <- (14 + 177 * t) * side - r * .224 * depth
    list(x = x + .155 * y, y = y - .155 * x, z = depth)
  }
  paper <- "#F6F9F8"
  # A restrained contact shadow, kept inside the image bounds.
  phi <- seq(0, 2 * pi, length.out = 181)
  for (i in seq(1, .01, length.out = 60)) {
    polygon(-20 + 163 * i * cos(phi), -229 + 17 * i * sin(phi),
            border = NA, col = "#133E4502")
  }
  stream <- function(side, palette) {
    t <- seq(0, 1, length.out = 161)
    ramp <- grDevices::colorRampPalette(palette)(256)
    n <- 232L
    angles <- 2 * pi * (seq_len(n) - 1) / n
    for (i in order(sin(angles))) {
      a <- angles[i]
      pt <- project(t, a, side)
      shade <- (.5 + .5 * sin(a + .54)) * .70 + .30 * (.5 + .5 * sin(2 * a - .5))
      col <- ramp[1 + floor(254 * shade)]
      lines(pt$x, pt$y, col = adjustcolor(col, alpha.f = .82),
            lwd = (0.72 + .32 * (1 + cos(a + .6))) * width / 660)
    }
    # Elliptical rims mark the ends of the two streams.
    rim <- project(1, phi, side)
    lines(rim$x, rim$y, col = adjustcolor(palette[3], .64), lwd = width / 500)
  }
  stream(1, c("#D1EDE8", "#63C2B7", "#007F78", "#005357", "#09393C"))
  stream(-1, c("#FFE2D1", "#FFB185", "#F57243", "#D4481E", "#A73119"))
  # The same square unit returns in the diagrams of active editing bins.
  for (i in seq(-2, 2)) {
    y <- i * 5.75
    x <- .155 * y + c(0, 1.4, -1, .75, 0)[i + 3]
    rect(x - 1.6, y - 1.6, x + 1.6, y + 1.6,
         col = if (i > 0) "#007F78" else "#DE562B", border = NA)
  }
  invisible(path)
}

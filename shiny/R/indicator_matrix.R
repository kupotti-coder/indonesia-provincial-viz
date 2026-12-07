plot_indicator_matrix <- function(axes, palette, selected_x, selected_y) {
  keys <- names(axes)
  colours <- biscale::bi_scale_fill(pal = palette, dim = 3)$palette(9)
  heat <- grDevices::colorRampPalette(c("#2166ac", "#f7f7f7", "#b35806"))(201)
  limits <- function(a) if (a$log) log10(a$limits) else a$limits
  n <- length(keys)
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  # HTML headings align with the full grid, including on narrow screens.
  graphics::par(mfrow = c(n, n), oma = rep(0, 4),
                mar = c(0.15, 0.15, 0.15, 0.15), xaxs = "r", yaxs = "r")
  for (i in seq_along(keys)) {
    y <- axes[[i]]
    for (j in seq_along(keys)) {
      x <- axes[[j]]
      plot.new()
      if (is.null(x) || is.null(y)) {
        plot.window(c(0, 1), c(0, 1))
        text(0.5, 0.5, "No data", col = "grey45", cex = 1.05)
      } else if (i == j) {
        h <- hist(x$score, breaks = "Sturges", plot = FALSE)
        curve <- density(x$score, from = min(x$score), to = max(x$score))
        plot.window(range(limits(x), h$breaks), c(0, max(h$density, curve$y)))
        rect(head(h$breaks, -1), 0, tail(h$breaks, -1), h$density,
             col = "#c4d7e6", border = "white")
        lines(curve$x, curve$y, col = "#254d70", lwd = 1.6)
      } else if (i < j) {
        plot.window(limits(x), limits(y))
        cells <- paste(x$class, y$class, sep = "-")
        points(x$score, y$score, pch = 21, bg = colours[cells],
               col = "grey35", lwd = 0.6, cex = 0.9)
      } else {
        r <- cor(x$score, y$score)
        plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
        rect(0, 0, 1, 1, col = heat[round((r + 1) * 100) + 1], border = NA)
        text(0.5, 0.5, sprintf("%.2f", r), col = if (abs(r) > 0.68) "white" else "black",
             cex = 1.4)
      }
      selected <- (keys[j] == selected_x && keys[i] == selected_y) ||
                  (keys[j] == selected_y && keys[i] == selected_x)
      box(col = if (selected) "#d71920" else "grey80", lwd = if (selected) 4 else 0.6)
    }
  }
}

plot_cross <- function(geo, x, y, year, palette) {
  geo$x <- x$value
  geo$y <- y$value
  geo$cell <- paste(x$class, y$class, sep = "-")
  geo$tip <- sprintf("%s\n%s: %s\n%s: %s", geo$prov_name,
                     sub("^GRDP per capita$", "GRDP", x$label), x$text,
                     sub("^GRDP per capita$", "GRDP", y$label), y$text)
  fill <- biscale::bi_scale_fill(pal = palette, dim = 3)
  map <- ggplot(geo) +
    ggiraph::geom_sf_interactive(aes(fill = cell, tooltip = tip, data_id = prov_name),
                                 colour = "white", linewidth = 0.15, show.legend = FALSE) +
    fill + theme_void() +
    labs(title = sprintf("Provincial map (%d)", year), subtitle = "Colours use fixed 2024 tertiles",
         caption = sprintf("%s (%s)  ×  %s (%s)", x$label, x$unit, y$label, y$unit))
  legend <- biscale::bi_legend(pal = palette, dim = 3, xlab = x$label, ylab = y$label, size = 8)
  map <- cowplot::ggdraw() + cowplot::draw_plot(map) + cowplot::draw_plot(legend, 0.02, 0.10, 0.30, 0.25)

  points <- sf::st_drop_geometry(geo)
  axis_label <- function(a) {
    sprintf("%s (%s%s)", a$label, a$unit, if (a$log) ", log scale" else "")
  }
  scatter <- ggplot(points, aes(x, y)) +
    ggiraph::geom_point_interactive(aes(fill = cell, data_id = prov_name),
                                    shape = 21, size = 3.6, colour = "grey35", show.legend = FALSE) +
    fill +
    scale_x_continuous(trans = if (x$log) "log10" else "identity", limits = x$limits) +
    scale_y_continuous(trans = if (y$log) "log10" else "identity", limits = y$limits) +
    labs(title = sprintf("%s × %s", x$label, y$label),
         subtitle = sprintf("33 provinces  |  r = %.2f (plotted scales)", cor(x$score, y$score)),
         x = axis_label(x), y = axis_label(y))
  cowplot::plot_grid(map, scatter, nrow = 1, rel_widths = c(1.45, 1))
}

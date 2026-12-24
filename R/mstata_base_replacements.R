# Base R replacements for the few dplyr and ggplot2 calls mstATA used.

left_join_stage <- function(x, y) {
  extra <- setdiff(names(y), "stage")
  x[extra] <- y[match(x$stage, y$stage), extra, drop = FALSE]
  x
}

plot_curves <- function(df, y, color_var, facet_var, ylab, legend_title,
                        ylim = NULL, legend = TRUE) {
  groups <- unique(as.character(df[[color_var]]))
  facets <- if (is.null(facet_var)) "" else unique(as.character(df[[facet_var]]))
  cols <- grDevices::hcl.colors(max(length(groups), 2), "Dark 3")
  if (is.null(ylim)) ylim <- c(0, max(df[[y]], na.rm = TRUE) * 1.05)
  old <- graphics::par(mfrow = grDevices::n2mfrow(length(facets)), mar = c(4, 4, 2, 1))
  on.exit(graphics::par(old))
  for (f in facets) {
    d <- if (is.null(facet_var)) df else df[as.character(df[[facet_var]]) == f, ]
    graphics::plot(range(df$theta), ylim, type = "n", xlab = expression(theta),
                   ylab = ylab, main = f, las = 1)
    graphics::grid(col = "grey90", lty = 1)
    for (g in seq_along(groups)) {
      s <- d[as.character(d[[color_var]]) == groups[g], ]
      s <- s[order(s$theta), ]
      graphics::lines(s$theta, s[[y]], col = cols[g], lwd = 2)
    }
    if (legend) graphics::legend("topright", groups, col = cols, lwd = 2,
                                 bty = "n", title = legend_title, cex = 0.8)
  }
  invisible(df)
}

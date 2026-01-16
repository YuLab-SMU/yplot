#' Render plot using grid graphics
#'
#' @param plot A yplot_built object
#' @param ... Additional arguments
#' @export
render_grid <- function(plot, ...) {
  if (!requireNamespace("grid", quietly = TRUE)) {
    stop("Package 'grid' is required for this backend")
  }

  if (inherits(plot, "yplot")) {
    plot <- y_build(plot)
  }
  if (!inherits(plot, "yplot_built")) {
    stop("plot must be a yplot_built object")
  }
  
  if (length(plot$layers) == 0) {
    warning("No layers to plot")
    return(invisible(NULL))
  }
  
  x_range <- plot$ranges$x
  y_range <- plot$ranges$y
  
  grid::grid.newpage()
  
  # Create a viewport with margins
  grid::pushViewport(grid::plotViewport(c(5, 4, 2, 2)))
  
  # Create data viewport
  grid::pushViewport(grid::dataViewport(xscale = x_range, yscale = y_range))
  
  # Axes
  grid::grid.xaxis()
  grid::grid.yaxis()
  
  # Box
  grid::grid.rect()
  
  labels <- plot$labels
  xlab <- if (is.null(labels[["x"]])) "" else labels[["x"]]
  ylab <- if (is.null(labels[["y"]])) "" else labels[["y"]]
  grid::grid.text(xlab, y = grid::unit(-3, "lines"))
  grid::grid.text(ylab, x = grid::unit(-3, "lines"), rot = 90)
  
  # Layers
  for (layer in plot$layers) {
    layer_df <- layer$data
    col <- if (!is.null(layer$params$color)) layer$params$color else "black"
    size <- if (!is.null(layer$params$size)) layer$params$size else 0.5
    
    if (layer$geom == "point") {
      grid::grid.points(layer_df$x, layer_df$y, gp = grid::gpar(col = col, fill = col), pch = 19, size = grid::unit(size, "char"))
    } else if (layer$geom == "line") {
      grid::grid.lines(layer_df$x, layer_df$y, gp = grid::gpar(col = col, lwd = size))
    }
  }
  
  grid::popViewport(2) # Pop data and plot viewports

  invisible(NULL)
}

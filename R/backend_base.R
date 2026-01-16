#' Render plot using base graphics
#'
#' @param plot A yplot_built object
#' @param ... Additional arguments
#' @export
render_base <- function(plot, ...) {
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
  x_pad <- if (diff(x_range) == 0) 1 else diff(x_range) * 0.05
  y_pad <- if (diff(y_range) == 0) 1 else diff(y_range) * 0.05
  
  # Ensure a device is open if none exists
  if (grDevices::dev.cur() == 1) {
    grDevices::dev.new()
  }
  
  # Setup Canvas
  graphics::plot.new()
  graphics::plot.window(xlim = x_range + c(-x_pad, x_pad), 
                        ylim = y_range + c(-y_pad, y_pad))
  graphics::box()
  graphics::axis(1)
  graphics::axis(2)
  
  labels <- plot$labels
  xlab <- if (is.null(labels[["x"]])) "" else labels[["x"]]
  ylab <- if (is.null(labels[["y"]])) "" else labels[["y"]]
  graphics::title(xlab = xlab, ylab = ylab)
  
  # Render Layers
  for (layer in plot$layers) {
    layer_df <- layer$data
    col <- if (!is.null(layer$params$color)) layer$params$color else "black"
    size <- if (!is.null(layer$params$size)) layer$params$size else 1
    
    if (layer$geom == "point") {
      graphics::points(layer_df$x, layer_df$y, col = col, pch = 19, cex = size)
    } else if (layer$geom == "line") {
      graphics::lines(layer_df$x, layer_df$y, col = col, lwd = size)
    }
  }

  invisible(NULL)
}

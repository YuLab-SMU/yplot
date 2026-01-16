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

  # Ensure a device is open if none exists
  if (grDevices::dev.cur() == 1) {
    if (interactive()) {
      grDevices::dev.new()
    } else {
      tmp <- tempfile(fileext = ".pdf")
      grDevices::pdf(tmp)
      on.exit(grDevices::dev.off(), add = TRUE)
    }
  }

  if (!is.null(plot$panels)) {
    n_panels <- length(plot$panels)
    if (n_panels == 0) {
      warning("No panels to plot")
      return(invisible(NULL))
    }
    ncol <- plot$facet$ncol
    if (is.null(ncol) || !is.finite(ncol) || ncol < 1) {
      ncol <- ceiling(sqrt(n_panels))
    }
    nrow <- ceiling(n_panels / ncol)
    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
    graphics::par(mfrow = c(nrow, ncol))

    for (panel in plot$panels) {
      panel_plot <- plot
      panel_plot$layers <- panel$layers
      panel_plot$panels <- NULL
      panel_plot$facet <- NULL
      render_base(panel_plot, ...)
      if (!is.null(plot$facet$var) && !is.null(panel$value)) {
        graphics::title(main = paste0(plot$facet$var, " = ", panel$value))
      }
    }
    return(invisible(NULL))
  }

  if (length(plot$layers) == 0) {
    warning("No layers to plot")
    return(invisible(NULL))
  }

  x_range <- plot$ranges$x
  y_range <- plot$ranges$y
  x_pad <- if (diff(x_range) == 0) 1 else diff(x_range) * 0.05
  y_pad <- if (diff(y_range) == 0) 1 else diff(y_range) * 0.05
  
  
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
    default_col <- if (!is.null(layer$params$color)) layer$params$color else "black"
    default_fill <- if (!is.null(layer$params$fill)) layer$params$fill else default_col
    default_size <- if (!is.null(layer$params$size)) layer$params$size else 1
    default_alpha <- if (!is.null(layer$params$alpha)) layer$params$alpha else NULL

    col <- if (!is.null(layer_df$colour)) layer_df$colour else default_col
    fill <- if (!is.null(layer_df$colour)) layer_df$colour else default_fill
    size <- if (!is.null(layer_df$size)) layer_df$size else default_size
    alpha <- if (!is.null(layer_df$alpha)) layer_df$alpha else default_alpha

    if (!is.null(alpha)) {
      alpha <- pmin(pmax(alpha, 0), 1)
      if (length(alpha) == 1) {
        col <- grDevices::adjustcolor(col, alpha.f = alpha)
      } else {
        col <- rep(col, length.out = length(alpha))
        col <- vapply(seq_along(col), function(i) {
          a <- alpha[[i]]
          c <- col[[i]]
          if (!is.finite(a) || is.na(c) || !nzchar(c)) {
            return(c)
          }
          rgb <- tryCatch(grDevices::col2rgb(c), error = function(e) NULL)
          if (is.null(rgb)) {
            return(c)
          }
          grDevices::rgb(rgb[1, 1], rgb[2, 1], rgb[3, 1], alpha = round(a * 255), maxColorValue = 255)
        }, character(1))
      }
    }
    
    if (layer$geom == "point") {
      graphics::points(layer_df$x, layer_df$y, col = col, pch = 19, cex = size)
    } else if (layer$geom == "line") {
      col_idx <- which(!is.na(col))
      size_idx <- which(!is.na(size))
      line_col <- if (length(col) > 1) col[[if (length(col_idx) == 0) 1 else col_idx[[1]]]] else col
      line_size <- if (length(size) > 1) size[[if (length(size_idx) == 0) 1 else size_idx[[1]]]] else size
      graphics::lines(layer_df$x, layer_df$y, col = line_col, lwd = line_size)
    } else if (layer$geom == "bar") {
      if (is.null(layer_df$xmin) || is.null(layer_df$xmax) || is.null(layer_df$ymin) || is.null(layer_df$ymax)) {
        stop("bar geom requires xmin/xmax/ymin/ymax")
      }
      border <- if (!is.null(layer$params$border)) layer$params$border else NA
      if (!is.null(alpha)) {
        if (length(alpha) == 1) {
          fill <- grDevices::adjustcolor(fill, alpha.f = alpha)
        } else {
          fill <- rep(fill, length.out = length(alpha))
          fill <- vapply(seq_along(fill), function(i) {
            a <- alpha[[i]]
            c <- fill[[i]]
            if (!is.finite(a) || is.na(c) || !nzchar(c)) {
              return(c)
            }
            rgb <- tryCatch(grDevices::col2rgb(c), error = function(e) NULL)
            if (is.null(rgb)) {
              return(c)
            }
            grDevices::rgb(rgb[1, 1], rgb[2, 1], rgb[3, 1], alpha = round(a * 255), maxColorValue = 255)
          }, character(1))
        }
      }
      graphics::rect(layer_df$xmin, layer_df$ymin, layer_df$xmax, layer_df$ymax, col = fill, border = border, lwd = size)
    }
  }

  invisible(NULL)
}

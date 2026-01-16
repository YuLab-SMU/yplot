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

  if (grDevices::dev.cur() == 1) {
    if (interactive()) {
      grDevices::dev.new()
    } else {
      tmp <- tempfile(fileext = ".pdf")
      grDevices::pdf(tmp)
      on.exit(grDevices::dev.off(), add = TRUE)
    }
  }
  
  x_range <- plot$ranges$x
  y_range <- plot$ranges$y

  clip <- TRUE
  if (!is.null(plot$coord) && !is.null(plot$coord$clip)) {
    clip <- isTRUE(plot$coord$clip)
  }

  theme <- plot$theme %||% list()
  axis_text_size <- theme$axis_text_size %||% 11
  axis_title_size <- theme$axis_title_size %||% 12
  panel_background <- theme$panel_background %||% "white"
  panel_border <- theme$panel_border %||% "grey60"

  draw_panel <- function(layers, xlab, ylab, title = NULL) {
    grid::pushViewport(grid::plotViewport(c(5, 4, 2, 2)))
    if (!is.null(title)) {
      grid::grid.text(title, x = grid::unit(0.5, "npc"), y = grid::unit(1, "npc") + grid::unit(0.6, "lines"), gp = grid::gpar(fontsize = axis_title_size))
    }
    grid::pushViewport(grid::dataViewport(xscale = x_range, yscale = y_range))
    grid::grid.xaxis(gp = grid::gpar(fontsize = axis_text_size))
    grid::grid.yaxis(gp = grid::gpar(fontsize = axis_text_size))
    grid::grid.rect(gp = grid::gpar(fill = panel_background, col = panel_border))
    grid::grid.text(xlab, y = grid::unit(-3, "lines"), gp = grid::gpar(fontsize = axis_title_size))
    grid::grid.text(ylab, x = grid::unit(-3, "lines"), rot = 90, gp = grid::gpar(fontsize = axis_title_size))

    grid::pushViewport(grid::viewport(xscale = x_range, yscale = y_range, clip = if (clip) "on" else "off"))
    for (layer in layers) {
      layer_df <- layer$data
      default_col <- if (!is.null(layer$params$color)) layer$params$color else "black"
      default_fill <- if (!is.null(layer$params$fill)) layer$params$fill else default_col
      default_size <- if (!is.null(layer$params$size)) layer$params$size else 0.5
      default_alpha <- if (!is.null(layer$params$alpha)) layer$params$alpha else NULL

      col <- if (!is.null(layer_df$colour)) layer_df$colour else default_col
      fill <- if (!is.null(layer_df$colour)) layer_df$colour else default_fill
      size <- if (!is.null(layer_df$size)) layer_df$size else default_size
      alpha <- if (!is.null(layer_df$alpha)) layer_df$alpha else default_alpha
      
      if (layer$geom == "point") {
        gp <- grid::gpar(col = col, fill = col)
        if (!is.null(alpha)) {
          gp <- grid::gpar(col = col, fill = col, alpha = alpha)
        }
        grid::grid.points(layer_df$x, layer_df$y, gp = gp, pch = 19, size = grid::unit(size, "char"), default.units = "native")
      } else if (layer$geom == "line") {
        col_idx <- which(!is.na(col))
        size_idx <- which(!is.na(size))
        line_col <- if (length(col) > 1) col[[if (length(col_idx) == 0) 1 else col_idx[[1]]]] else col
        line_size <- if (length(size) > 1) size[[if (length(size_idx) == 0) 1 else size_idx[[1]]]] else size
        gp <- grid::gpar(col = line_col, lwd = line_size)
        if (!is.null(alpha)) {
          alpha_idx <- which(!is.na(alpha))
          line_alpha <- if (length(alpha) > 1) alpha[[if (length(alpha_idx) == 0) 1 else alpha_idx[[1]]]] else alpha
          gp <- grid::gpar(col = line_col, lwd = line_size, alpha = line_alpha)
        }
        grid::grid.lines(layer_df$x, layer_df$y, gp = gp, default.units = "native")
      } else if (layer$geom == "bar") {
        if (is.null(layer_df$xmin) || is.null(layer_df$xmax) || is.null(layer_df$ymin) || is.null(layer_df$ymax)) {
          stop("bar geom requires xmin/xmax/ymin/ymax")
        }
        x <- (layer_df$xmin + layer_df$xmax) / 2
        y <- (layer_df$ymin + layer_df$ymax) / 2
        w <- layer_df$xmax - layer_df$xmin
        h <- layer_df$ymax - layer_df$ymin
        border <- layer$params$border %||% NA
        gp <- grid::gpar(col = border, fill = fill, lwd = size)
        if (!is.null(alpha)) {
          gp <- grid::gpar(col = border, fill = fill, lwd = size, alpha = alpha)
        }
        grid::grid.rect(x = x, y = y, width = w, height = h, default.units = "native", gp = gp)
      }
    }
    grid::popViewport(1)
    grid::popViewport(2)
  }

  labels <- plot$labels
  xlab <- if (is.null(labels[["x"]])) "" else labels[["x"]]
  ylab <- if (is.null(labels[["y"]])) "" else labels[["y"]]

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
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow, ncol)))
    for (i in seq_len(n_panels)) {
      panel <- plot$panels[[i]]
      rr <- ((i - 1) %/% ncol) + 1
      cc <- ((i - 1) %% ncol) + 1
      grid::pushViewport(grid::viewport(layout.pos.row = rr, layout.pos.col = cc))
      title <- NULL
      if (!is.null(plot$facet$var) && !is.null(panel$value)) {
        title <- paste0(plot$facet$var, " = ", panel$value)
      }
      draw_panel(panel$layers, xlab = xlab, ylab = ylab, title = title)
      grid::popViewport(1)
    }
    grid::popViewport(1)
  } else {
    if (length(plot$layers) == 0) {
      warning("No layers to plot")
      return(invisible(NULL))
    }
    grid::grid.newpage()
    draw_panel(plot$layers, xlab = xlab, ylab = ylab)
  }

  has_colour_guide <- !is.null(plot$guides$colour)
  if (has_colour_guide) {
    guide <- plot$guides$colour
    n <- length(guide$keys)

    legend_vp <- grid::viewport(
      x = grid::unit(1, "npc") - grid::unit(0.5, "lines"),
      y = grid::unit(1, "npc") - grid::unit(0.5, "lines"),
      just = c("right", "top"),
      width = grid::unit(7, "lines"),
      height = grid::unit(n + 2.5, "lines")
    )

    grid::pushViewport(legend_vp)
    grid::grid.rect(gp = grid::gpar(fill = "white", col = "grey60"))
    grid::grid.text(guide$title %||% "colour", x = grid::unit(0.5, "lines"), y = grid::unit(n + 2, "lines"), just = "left")

    y0 <- n + 1.2
    for (i in seq_len(n)) {
      yy <- grid::unit(y0 - i, "lines")
      grid::grid.points(x = grid::unit(0.8, "lines"), y = yy, pch = 19, gp = grid::gpar(col = guide$values[[i]], fill = guide$values[[i]]), size = grid::unit(0.6, "char"))
      grid::grid.text(guide$keys[[i]], x = grid::unit(1.6, "lines"), y = yy, just = "left")
    }

    grid::popViewport(1)
  }

  invisible(NULL)
}

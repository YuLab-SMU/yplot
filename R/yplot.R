#' Set or update the rendering backend
#'
#' This function can be used in two ways:
#' 1. As a global setting: `yplot_backend("base")`
#' 2. As a pipe component: `p |> yplot_backend("grid")`
#'
#' @param x Either a yplot object (for pipe) or a string (for global setting)
#' @param backend The backend name ("base", "grid", "d3"). Only required if x is a yplot object.
#'
#' @return If setting globally, returns invisible backend name. If piping, returns updated yplot object.
#' @export
yplot_backend <- function(x, backend = NULL) {
  if (is.character(x) && is.null(backend)) {
    # Global setting
    options(yplot.backend = x)
    message("Global backend set to: ", x)
    return(invisible(x))
  } else if (inherits(x, "yplot") && !is.null(backend)) {
    # Pipe setting
    x$backend <- backend
    return(x)
  } else {
    stop("Invalid usage. Use yplot_backend('name') for global setting or plot |> yplot_backend('name') for specific plot.")
  }
}

.yplot_backend_registry <- new.env(parent = emptyenv())

.yplot_ensure_backends <- function() {
  if (isTRUE(.yplot_backend_registry[[".initialized"]])) {
    return(invisible(NULL))
  }

  .yplot_backend_registry[["base"]] <- list(
    render = function(plot, ...) {
      render_base(plot, ...)
    }
  )
  .yplot_backend_registry[["grid"]] <- list(
    render = function(plot, ...) {
      render_grid(plot, ...)
    }
  )
  .yplot_backend_registry[["d3"]] <- list(
    render = function(plot, file = NULL, open = TRUE, ...) {
      render_d3(plot, file = file, open = open, ...)
    }
  )

  .yplot_backend_registry[[".initialized"]] <- TRUE
  invisible(NULL)
}

.yplot_get_backend <- function(name) {
  .yplot_ensure_backends()
  renderer <- .yplot_backend_registry[[name]]
  if (is.null(renderer)) {
    stop("Unknown backend: ", name)
  }
  renderer
}

.yplot_unregister_backend <- function(name) {
  .yplot_ensure_backends()
  if (exists(name, envir = .yplot_backend_registry, inherits = FALSE)) {
    rm(list = name, envir = .yplot_backend_registry)
  }
  invisible(NULL)
}

#' Register a rendering backend
#'
#' @param name Backend name
#' @param renderer A list with a function element `render`
#' @param overwrite Whether to overwrite an existing backend
#'
#' @return Backend name (invisibly)
#' @export
yplot_register_backend <- function(name, renderer, overwrite = TRUE) {
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(name)) {
    stop("name must be a non-empty string")
  }
  if (!is.list(renderer) || is.null(renderer$render) || !is.function(renderer$render)) {
    stop("renderer must be a list with a function element 'render'")
  }

  .yplot_ensure_backends()
  if (!isTRUE(overwrite) && exists(name, envir = .yplot_backend_registry, inherits = FALSE)) {
    stop("Backend already exists: ", name)
  }
  .yplot_backend_registry[[name]] <- renderer
  invisible(name)
}

#' Create a yplot object
#'
#' @param data A data frame
#' @param mapping Default list of aesthetic mappings to use for plot
#' @param backend The default backend to use for rendering. If NULL, uses global option "yplot.backend" (defaults to "base").
#'
#' @return A yplot object
#' @export
yplot <- function(data = NULL, mapping = y_aes(), backend = NULL) {
  structure(
    list(
      data = data,
      mapping = mapping,
      layers = list(),
      scales = list(),
      theme = list(),
      coord = NULL,
      facet = NULL,
      backend = backend
    ),
    class = "yplot"
  )
}

#' Construct aesthetic mappings
#'
#' @param ... List of name-value pairs
#'
#' @return A list of aesthetic mappings
#' @export
y_aes <- function(...) {
  args <- as.list(match.call())[-1]
  structure(args, class = "uneval")
}

#' Identity stat
#'
#' @return A stat object
#' @export
y_stat_identity <- function() {
  stat_identity()
}

#' Bin stat (histogram)
#'
#' @param bins Number of bins
#' @param binwidth Bin width
#'
#' @return A stat object
#' @export
y_stat_bin <- function(bins = 30, binwidth = NULL) {
  stat_bin(bins = bins, binwidth = binwidth)
}

#' Smooth stat
#'
#' @param span Smoother span
#' @param n Number of points to draw
#'
#' @return A stat object
#' @export
y_stat_smooth <- function(span = 0.75, n = 80) {
  stat_smooth(span = span, n = n)
}

#' Identity position adjustment
#'
#' @return A position object
#' @export
y_position_identity <- function() {
  position_identity()
}

#' Jitter position adjustment
#'
#' @param width Jitter width
#' @param height Jitter height
#' @param seed Random seed used for jitter
#'
#' @return A position object
#' @export
y_position_jitter <- function(width = NULL, height = NULL, seed = 1) {
  position_jitter(width = width, height = height, seed = seed)
}

#' Cartesian coordinate system
#'
#' @param plot A yplot object
#' @param xlim Numeric vector of length 2
#' @param ylim Numeric vector of length 2
#' @param clip Whether to clip to the panel
#'
#' @return A yplot object
#' @export
y_coord_cartesian <- function(plot, xlim = NULL, ylim = NULL, clip = TRUE) {
  plot$coord <- list(type = "cartesian", xlim = xlim, ylim = ylim, clip = clip)
  plot
}

#' Facet wrap
#'
#' @param plot A yplot object
#' @param facets A formula like ~ var, or a column name
#' @param ncol Number of columns
#'
#' @return A yplot object
#' @export
y_facet_wrap <- function(plot, facets, ncol = NULL) {
  expr <- NULL
  if (inherits(facets, "formula")) {
    expr <- rlang::f_rhs(facets)
  } else {
    expr <- rlang::enquo(facets)
  }
  plot$facet <- list(type = "wrap", expr = expr, ncol = ncol)
  plot
}

#' Theme
#'
#' @param plot A yplot object
#' @param axis_text_size Axis tick label size
#' @param axis_title_size Axis title size
#' @param panel_background Panel background color
#' @param panel_border Panel border color
#'
#' @return A yplot object
#' @export
y_theme <- function(plot,
                    axis_text_size = 11,
                    axis_title_size = 12,
                    panel_background = "white",
                    panel_border = "grey60") {
  plot$theme <- utils::modifyList(plot$theme %||% list(), list(
    axis_text_size = axis_text_size,
    axis_title_size = axis_title_size,
    panel_background = panel_background,
    panel_border = panel_border
  ))
  plot
}

set_scale <- function(plot, scale) {
  plot$scales[[scale$aesthetic]] <- scale
  plot
}

#' Continuous colour scale
#'
#' @param plot A yplot object
#' @param palette A vector of colours defining the gradient
#' @param na_value Colour for missing values
#'
#' @return A yplot object
#' @export
y_scale_colour_continuous <- function(plot, palette = c("#132B43", "#56B1F7"), na_value = "#808080") {
  set_scale(plot, scale_colour_continuous(palette = palette, na_value = na_value))
}

#' Discrete colour scale
#'
#' @param plot A yplot object
#' @param palette A vector of colours used to interpolate a palette
#' @param na_value Colour for missing values
#'
#' @return A yplot object
#' @export
y_scale_colour_discrete <- function(plot, palette = NULL, na_value = "#808080") {
  set_scale(plot, scale_colour_discrete(palette = palette, na_value = na_value))
}

#' Continuous color scale
#'
#' @param plot A yplot object
#' @param palette A vector of colours defining the gradient
#' @param na_value Colour for missing values
#'
#' @return A yplot object
#' @export
y_scale_color_continuous <- function(plot, palette = c("#132B43", "#56B1F7"), na_value = "#808080") {
  y_scale_colour_continuous(plot, palette = palette, na_value = na_value)
}

#' Discrete color scale
#'
#' @param plot A yplot object
#' @param palette A vector of colours used to interpolate a palette
#' @param na_value Colour for missing values
#'
#' @return A yplot object
#' @export
y_scale_color_discrete <- function(plot, palette = NULL, na_value = "#808080") {
  y_scale_colour_discrete(plot, palette = palette, na_value = na_value)
}

#' Continuous size scale
#'
#' @param plot A yplot object
#' @param range Output size range
#'
#' @return A yplot object
#' @export
y_scale_size_continuous <- function(plot, range = c(0.5, 2)) {
  set_scale(plot, scale_size_continuous(range = range))
}

#' Continuous alpha scale
#'
#' @param plot A yplot object
#' @param range Output alpha range
#'
#' @return A yplot object
#' @export
y_scale_alpha_continuous <- function(plot, range = c(0.2, 1)) {
  set_scale(plot, scale_alpha_continuous(range = range))
}

#' Build a plot specification into a backend-ready structure
#'
#' @param plot A yplot object
#'
#' @return A built plot object
#' @export
y_build <- function(plot) {
  if (!inherits(plot, "yplot")) {
    stop("plot must be a yplot object")
  }
  if (length(plot$layers) == 0) {
    stop("plot has no layers")
  }
  if (is.null(plot$data)) {
    stop("plot has no data")
  }
  
  plot_mapping <- normalize_aes_names(plot$mapping)

  build_layers <- function(facet_value = NULL, facet_expr = NULL) {
    lapply(plot$layers, function(layer) {
      layer_data <- if (!is.null(layer$data)) layer$data else plot$data
      if (!is.null(facet_value) && !is.null(facet_expr)) {
        facet_vec <- tryCatch(eval(facet_expr, envir = layer_data, enclos = parent.frame()), error = function(e) NULL)
        if (!is.null(facet_vec) && length(facet_vec) == nrow(layer_data)) {
          keep <- as.character(facet_vec) == facet_value
          keep[is.na(keep)] <- FALSE
          layer_data <- layer_data[keep, , drop = FALSE]
        }
      }

      layer_mapping <- merge_mappings(plot_mapping, layer$mapping)
      layer_mapping <- normalize_aes_names(layer_mapping)
      mapped <- eval_mappings(layer_data, layer_mapping)
      if (is.null(mapped)) {
        stop("Failed to evaluate mappings for a layer")
      }

      if (is.null(mapped$x)) {
        stop("Each layer must provide an x mapping")
      }

      stat_obj <- layer$stat %||% stat_identity()
      mapped <- apply_stat(mapped, stat_obj, layer$params)

      if (is.null(mapped$x) || is.null(mapped$y)) {
        stop("Layer does not have x/y after stat")
      }

      pos_obj <- layer$position %||% position_identity()
      mapped <- apply_position(mapped, pos_obj, layer$params)

      guides <- list()
      layer_labels <- get_labels(layer_mapping)

      if (!is.null(mapped$colour)) {
        sc <- resolve_scale(plot$scales, "colour", mapped$colour)
        res <- apply_colour_scale(mapped$colour, sc)
        mapped$colour <- res$values
        if (!is.null(res$guide)) {
          res$guide$title <- layer_labels[["colour"]] %||% "colour"
          guides$colour <- res$guide
        }
      }

      if (!is.null(mapped$size)) {
        sc <- resolve_scale(plot$scales, "size", mapped$size)
        mapped$size <- apply_size_scale(mapped$size, sc)
      }

      if (!is.null(mapped$alpha)) {
        sc <- resolve_scale(plot$scales, "alpha", mapped$alpha)
        mapped$alpha <- apply_alpha_scale(mapped$alpha, sc)
      }

      list(
        geom = layer$geom,
        data = mapped,
        params = layer$params,
        guides = guides,
        labels = layer_labels
      )
    })
  }

  facet <- plot$facet
  panels <- NULL
  built_layers <- NULL
  facet_info <- NULL
  if (!is.null(facet) && identical(facet$type, "wrap")) {
    facet_expr <- facet$expr
    facet_vec <- eval(facet_expr, envir = plot$data, enclos = parent.frame())
    facet_chr <- as.character(facet_vec)
    vals <- unique(facet_chr[!is.na(facet_chr)])
    var_label <- rlang::as_label(facet_expr)
    if (length(vals) == 0) {
      stop("No facet values")
    }
    panels <- lapply(vals, function(v) {
      list(value = v, layers = build_layers(facet_value = v, facet_expr = facet_expr))
    })
    facet_info <- list(type = "wrap", var = var_label, values = vals, ncol = facet$ncol)
  } else {
    built_layers <- build_layers()
  }
  
  all_layers <- built_layers
  if (!is.null(panels)) {
    all_layers <- unlist(lapply(panels, function(p) p$layers), recursive = FALSE)
  }

  xs <- unlist(lapply(all_layers, function(l) l$data$x), use.names = FALSE)
  ys <- unlist(lapply(all_layers, function(l) l$data$y), use.names = FALSE)
  
  xs <- xs[is.finite(xs)]
  ys <- ys[is.finite(ys)]
  if (length(xs) == 0 || length(ys) == 0) {
    stop("No finite x/y values after build")
  }
  
  ranges <- list(
    x = range(xs, na.rm = TRUE),
    y = range(ys, na.rm = TRUE)
  )

  coord <- plot$coord
  if (!is.null(coord) && identical(coord$type, "cartesian")) {
    if (!is.null(coord$xlim)) {
      ranges$x <- coord$xlim
    }
    if (!is.null(coord$ylim)) {
      ranges$y <- coord$ylim
    }
  }
  
  labels <- get_labels(plot_mapping)
  if (is.null(labels[["x"]]) || is.null(labels[["y"]])) {
    first_layer_labels <- all_layers[[1]]$labels
    labels[["x"]] <- labels[["x"]] %||% first_layer_labels[["x"]]
    labels[["y"]] <- labels[["y"]] %||% first_layer_labels[["y"]]
  }

  colour_guides <- lapply(all_layers, function(l) l$guides$colour)
  colour_guides <- colour_guides[!vapply(colour_guides, is.null, logical(1))]
  guides <- list()
  if (length(colour_guides) > 0) {
    guides$colour <- colour_guides[[1]]
  }
  
  structure(
    list(
      data = plot$data,
      mapping = plot_mapping,
      labels = labels,
      layers = built_layers,
      panels = panels,
      ranges = ranges,
      scales = plot$scales,
      theme = plot$theme,
      coord = coord,
      facet = facet_info,
      guides = guides
    ),
    class = "yplot_built"
  )
}

#' Print a yplot object
#'
#' This function dispatches the plot object to the appropriate renderer.
#'
#' @param x A yplot object
#' @param ... Additional arguments passed to the renderer
#' @method print yplot
#' @export
print.yplot <- function(x, ...) {
  # If backend is specified in dots, override the object's backend
  dots <- list(...)
  dots_backend <- dots$backend
  dots$backend <- NULL
  
  # Priority: 1. print argument, 2. object property, 3. global option, 4. default "base"
  backend <- if (!is.null(dots_backend)) {
    dots_backend
  } else if (!is.null(x$backend)) {
    x$backend
  } else {
    getOption("yplot.backend", "base")
  }

  built <- y_build(x)
  renderer <- .yplot_get_backend(backend)
  do.call(renderer$render, c(list(built), dots))
  invisible(x)
}

#' Save a plot to a file
#'
#' @param plot A yplot object
#' @param file Output file path
#' @param backend Backend name. If NULL, resolves the same way as print.
#' @param width Device width in inches (for bitmap/pdf devices)
#' @param height Device height in inches (for bitmap/pdf devices)
#' @param dpi DPI for bitmap devices
#' @param open Whether to open the saved file
#' @param ... Additional arguments passed to the renderer
#'
#' @return The output file path
#' @export
y_save <- function(plot, file, backend = NULL, width = 7, height = 5, dpi = 96, open = FALSE, ...) {
  if (!inherits(plot, "yplot")) {
    stop("plot must be a yplot object")
  }
  
  resolved_backend <- if (!is.null(backend)) {
    backend
  } else if (!is.null(plot$backend)) {
    plot$backend
  } else {
    getOption("yplot.backend", "base")
  }

  built <- y_build(plot)

  dots <- list(...)
  dots$backend <- NULL

  renderer <- .yplot_get_backend(resolved_backend)

  if (!(resolved_backend %in% c("base", "grid"))) {
    out <- do.call(renderer$render, c(list(built, file = file, open = open), dots))
    return(out %||% file)
  }

  ext <- tolower(tools::file_ext(file))
  if (ext == "png") {
    grDevices::png(file, width = width, height = height, units = "in", res = dpi)
  } else if (ext == "pdf") {
    grDevices::pdf(file, width = width, height = height)
  } else {
    stop("Unsupported file extension: ", ext)
  }

  on.exit(grDevices::dev.off(), add = TRUE)
  do.call(renderer$render, c(list(built), dots))

  if (isTRUE(open)) {
    utils::browseURL(normalizePath(file, winslash = "/", mustWork = FALSE))
  }

  file
}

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
  
  built_layers <- lapply(plot$layers, function(layer) {
    layer_data <- if (!is.null(layer$data)) layer$data else plot$data
    layer_mapping <- merge_mappings(plot$mapping, layer$mapping)
    mapped <- eval_mappings(layer_data, layer_mapping)
    if (is.null(mapped)) {
      stop("Failed to evaluate mappings for a layer")
    }
    list(
      geom = layer$geom,
      data = mapped,
      params = layer$params
    )
  })
  
  xs <- unlist(lapply(built_layers, function(l) l$data$x), use.names = FALSE)
  ys <- unlist(lapply(built_layers, function(l) l$data$y), use.names = FALSE)
  
  xs <- xs[is.finite(xs)]
  ys <- ys[is.finite(ys)]
  if (length(xs) == 0 || length(ys) == 0) {
    stop("No finite x/y values after build")
  }
  
  ranges <- list(
    x = range(xs, na.rm = TRUE),
    y = range(ys, na.rm = TRUE)
  )
  
  labels <- get_labels(plot$mapping)
  
  structure(
    list(
      data = plot$data,
      mapping = plot$mapping,
      labels = labels,
      layers = built_layers,
      ranges = ranges,
      scales = plot$scales,
      theme = plot$theme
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
  dots_backend <- list(...)$backend
  
  # Priority: 1. print argument, 2. object property, 3. global option, 4. default "base"
  backend <- if (!is.null(dots_backend)) {
    dots_backend
  } else if (!is.null(x$backend)) {
    x$backend
  } else {
    getOption("yplot.backend", "base")
  }
  
  if (backend == "base") {
    render_base(y_build(x), ...)
  } else if (backend == "grid") {
    render_grid(y_build(x), ...)
  } else if (backend == "d3") {
    render_d3(y_build(x), ...)
  } else {
    stop("Unknown backend: ", backend)
  }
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
  
  if (resolved_backend == "d3") {
    out <- render_d3(built, file = file, open = open, ...)
    return(out)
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

  if (resolved_backend == "base") {
    render_base(built, ...)
  } else if (resolved_backend == "grid") {
    render_grid(built, ...)
  } else {
    stop("Unknown backend: ", resolved_backend)
  }
  
  if (isTRUE(open)) {
    utils::browseURL(normalizePath(file, winslash = "/", mustWork = FALSE))
  }
  
  file
}

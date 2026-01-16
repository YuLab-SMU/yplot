#' Create a layer (Internal)
#'
#' @param geom The geometry type (string)
#' @param mapping Aesthetic mappings
#' @param data Data for this layer
#' @param ... Additional parameters
#'
#' @return A layer object
new_layer <- function(geom, mapping = NULL, data = NULL, ...) {
  structure(
    list(
      geom = geom,
      mapping = mapping,
      data = data,
      stat = NULL,
      position = NULL,
      params = list(...)
    ),
    class = "layer"
  )
}

#' Add a layer to the plot
#'
#' @param plot A yplot object
#' @param layer A layer object
#'
#' @return A yplot object
add_layer <- function(plot, layer) {
  plot$layers <- append(plot$layers, list(layer))
  plot
}

#' Point geometry
#'
#' @param plot A yplot object
#' @param mapping Set of aesthetic mappings created by y_aes()
#' @param data The data to be displayed in this layer
#' @param ... Other arguments passed on to layer
#'
#' @export
y_point <- function(plot, mapping = NULL, data = NULL, ...) {
  dots <- list(...)
  stat <- dots$stat %||% stat_identity()
  position <- dots$position %||% position_identity()
  dots$stat <- NULL
  dots$position <- NULL
  l <- do.call(new_layer, c(list(geom = "point", mapping = mapping, data = data), dots))
  l$stat <- stat
  l$position <- position
  add_layer(plot, l)
}

#' Line geometry
#'
#' @param plot A yplot object
#' @param mapping Set of aesthetic mappings created by y_aes()
#' @param data The data to be displayed in this layer
#' @param ... Other arguments passed on to layer
#'
#' @export
y_line <- function(plot, mapping = NULL, data = NULL, ...) {
  dots <- list(...)
  stat <- dots$stat %||% stat_identity()
  position <- dots$position %||% position_identity()
  dots$stat <- NULL
  dots$position <- NULL
  l <- do.call(new_layer, c(list(geom = "line", mapping = mapping, data = data), dots))
  l$stat <- stat
  l$position <- position
  add_layer(plot, l)
}

#' Histogram geometry
#'
#' @param plot A yplot object
#' @param mapping Set of aesthetic mappings created by y_aes() (requires x)
#' @param data The data to be displayed in this layer
#' @param stat A stat object (default: y_stat_bin())
#' @param position A position object (default: y_position_identity())
#' @param ... Other arguments passed on to layer
#'
#' @export
y_histogram <- function(plot, mapping = NULL, data = NULL, stat = y_stat_bin(), position = y_position_identity(), ...) {
  dots <- list(...)
  l <- do.call(new_layer, c(list(geom = "bar", mapping = mapping, data = data), dots))
  l$stat <- stat
  l$position <- position
  add_layer(plot, l)
}

#' Smooth geometry
#'
#' @param plot A yplot object
#' @param mapping Set of aesthetic mappings created by y_aes() (requires x and y)
#' @param data The data to be displayed in this layer
#' @param stat A stat object (default: y_stat_smooth())
#' @param position A position object (default: y_position_identity())
#' @param ... Other arguments passed on to layer
#'
#' @export
y_smooth <- function(plot, mapping = NULL, data = NULL, stat = y_stat_smooth(), position = y_position_identity(), ...) {
  dots <- list(...)
  l <- do.call(new_layer, c(list(geom = "line", mapping = mapping, data = data), dots))
  l$stat <- stat
  l$position <- position
  add_layer(plot, l)
}

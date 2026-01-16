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
  l <- new_layer(geom = "point", mapping = mapping, data = data, ...)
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
  l <- new_layer(geom = "line", mapping = mapping, data = data, ...)
  add_layer(plot, l)
}

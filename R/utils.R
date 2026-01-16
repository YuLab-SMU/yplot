#' Evaluate aesthetic mappings
#'
#' @param data The data frame
#' @param mapping The list of aesthetic mappings
#'
#' @return A data frame with mapped variables
eval_mappings <- function(data, mapping) {
  if (is.null(data) || length(mapping) == 0) {
    return(NULL)
  }
  
  # Evaluate each mapping in the context of the data
  result <- lapply(mapping, function(expr) {
    eval(expr, envir = data, enclos = parent.frame())
  })
  
  as.data.frame(result, stringsAsFactors = FALSE)
}

merge_mappings <- function(base, override) {
  if (is.null(base)) {
    base <- structure(list(), class = "uneval")
  }
  if (is.null(override) || length(override) == 0) {
    return(base)
  }
  out <- base
  for (nm in names(override)) {
    out[[nm]] <- override[[nm]]
  }
  if (!inherits(out, "uneval")) {
    class(out) <- unique(c("uneval", class(out)))
  }
  out
}

#' Get variable names from mapping
#'
#' @param mapping The list of aesthetic mappings
#' @return A character vector of variable names (for labels)
get_labels <- function(mapping) {
  lapply(mapping, rlang::as_label)
}

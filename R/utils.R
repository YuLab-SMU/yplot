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

normalize_aes_names <- function(mapping) {
  if (is.null(mapping) || length(mapping) == 0) {
    return(mapping)
  }
  nms <- names(mapping)
  if (is.null(nms) || length(nms) == 0) {
    return(mapping)
  }
  nms[nms == "color"] <- "colour"
  names(mapping) <- nms
  mapping
}

is_discrete <- function(x) {
  is.factor(x) || is.character(x) || is.logical(x)
}

stat_identity <- function(...) {
  list(name = "identity", params = list(...))
}

stat_bin <- function(bins = 30, binwidth = NULL) {
  list(name = "bin", params = list(bins = bins, binwidth = binwidth))
}

stat_smooth <- function(span = 0.75, n = 80) {
  list(name = "smooth", params = list(span = span, n = n))
}

position_identity <- function(...) {
  list(name = "identity", params = list(...))
}

position_jitter <- function(width = NULL, height = NULL, seed = 1) {
  list(name = "jitter", params = list(width = width, height = height, seed = seed))
}

rep_if_constant <- function(x, n) {
  if (is.null(x)) {
    return(NULL)
  }
  if (length(x) == 1) {
    return(rep(x, n))
  }
  if (length(x) > 1 && all(x == x[[1]], na.rm = TRUE)) {
    return(rep(x[[1]], n))
  }
  NULL
}

apply_stat <- function(mapped, stat, layer_params) {
  if (is.null(stat) || is.null(stat$name) || stat$name == "identity") {
    return(mapped)
  }
  if (stat$name == "bin") {
    if (is.null(mapped$x)) {
      stop("stat_bin requires an x mapping")
    }
    x <- suppressWarnings(as.numeric(mapped$x))
    ok <- is.finite(x)
    x <- x[ok]
    if (length(x) == 0) {
      stop("No finite x values for stat_bin")
    }

    bins <- layer_params$bins %||% stat$params$bins %||% 30
    binwidth <- layer_params$binwidth %||% stat$params$binwidth
    breaks <- bins
    if (!is.null(binwidth) && is.finite(binwidth) && binwidth > 0) {
      r <- range(x, na.rm = TRUE)
      from <- floor(r[[1]] / binwidth) * binwidth
      to <- ceiling(r[[2]] / binwidth) * binwidth
      breaks <- seq(from, to, by = binwidth)
    }

    h <- graphics::hist(x, breaks = breaks, plot = FALSE)
    out <- data.frame(
      x = h$mids,
      y = h$counts,
      xmin = h$breaks[-length(h$breaks)],
      xmax = h$breaks[-1],
      ymin = 0,
      ymax = h$counts,
      stringsAsFactors = FALSE
    )
    n_out <- nrow(out)
    out$colour <- rep_if_constant(mapped$colour, n_out)
    out$size <- rep_if_constant(mapped$size, n_out)
    out$alpha <- rep_if_constant(mapped$alpha, n_out)
    return(out)
  }

  if (stat$name == "smooth") {
    if (is.null(mapped$x) || is.null(mapped$y)) {
      stop("stat_smooth requires x and y mappings")
    }
    x <- suppressWarnings(as.numeric(mapped$x))
    y <- suppressWarnings(as.numeric(mapped$y))
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]
    y <- y[ok]
    if (length(x) < 2) {
      stop("Not enough finite x/y values for stat_smooth")
    }

    span <- layer_params$span %||% stat$params$span %||% 0.75
    n <- layer_params$n %||% stat$params$n %||% 80
    fit <- stats::lowess(x, y, f = span)
    xs <- seq(min(fit$x, na.rm = TRUE), max(fit$x, na.rm = TRUE), length.out = n)
    ys <- stats::approx(fit$x, fit$y, xout = xs, ties = mean)$y
    out <- data.frame(x = xs, y = ys, stringsAsFactors = FALSE)
    n_out <- nrow(out)
    out$colour <- rep_if_constant(mapped$colour, n_out)
    out$size <- rep_if_constant(mapped$size, n_out)
    out$alpha <- rep_if_constant(mapped$alpha, n_out)
    return(out)
  }

  stop("Unknown stat: ", stat$name)
}

apply_position <- function(mapped, position, layer_params) {
  if (is.null(position) || is.null(position$name) || position$name == "identity") {
    return(mapped)
  }
  if (position$name != "jitter") {
    stop("Unknown position: ", position$name)
  }
  if (is.null(mapped$x) || is.null(mapped$y)) {
    return(mapped)
  }

  old_seed <- NULL
  has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (has_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (!is.null(old_seed)) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  seed <- layer_params$seed %||% position$params$seed %||% 1
  if (!is.null(seed)) {
    set.seed(seed)
  }

  x <- mapped$x
  y <- mapped$y
  n <- length(x)

  width <- layer_params$width %||% position$params$width
  height <- layer_params$height %||% position$params$height
  if (is.null(width)) {
    rx <- range(x, na.rm = TRUE)
    width <- 0.01 * (if (diff(rx) == 0) 1 else diff(rx))
  }
  if (is.null(height)) {
    ry <- range(y, na.rm = TRUE)
    height <- 0.01 * (if (diff(ry) == 0) 1 else diff(ry))
  }

  mapped$x <- x + stats::runif(n, min = -width, max = width)
  mapped$y <- y + stats::runif(n, min = -height, max = height)
  mapped
}

scale_colour_continuous <- function(palette = c("#132B43", "#56B1F7"), na_value = "#808080") {
  list(aesthetic = "colour", type = "continuous", palette = palette, na_value = na_value)
}

scale_colour_discrete <- function(palette = NULL, na_value = "#808080") {
  list(aesthetic = "colour", type = "discrete", palette = palette, na_value = na_value)
}

scale_size_continuous <- function(range = c(0.5, 2)) {
  list(aesthetic = "size", type = "continuous", range = range)
}

scale_alpha_continuous <- function(range = c(0.2, 1)) {
  list(aesthetic = "alpha", type = "continuous", range = range)
}

resolve_scale <- function(plot_scales, aesthetic, values) {
  sc <- plot_scales[[aesthetic]]
  if (!is.null(sc)) {
    return(sc)
  }

  if (aesthetic == "colour") {
    if (is_discrete(values)) {
      return(scale_colour_discrete())
    }
    return(scale_colour_continuous())
  }
  if (aesthetic == "size") {
    return(scale_size_continuous())
  }
  if (aesthetic == "alpha") {
    return(scale_alpha_continuous())
  }

  NULL
}

rescale01 <- function(x, from = range(x, na.rm = TRUE)) {
  if (length(from) != 2 || any(!is.finite(from))) {
    return(rep(NA_real_, length(x)))
  }
  if (diff(from) == 0) {
    return(rep(0.5, length(x)))
  }
  (x - from[[1]]) / diff(from)
}

apply_colour_scale <- function(values, scale) {
  if (scale$type == "continuous") {
    out <- rep(scale$na_value %||% "#808080", length(values))
    values_num <- suppressWarnings(as.numeric(values))
    ok <- is.finite(values_num)
    if (!any(ok)) {
      return(list(values = out, guide = NULL))
    }
    pal <- grDevices::colorRampPalette(scale$palette %||% c("#132B43", "#56B1F7"))
    t <- rescale01(values_num[ok], range(values_num[ok], na.rm = TRUE))
    idx <- pmin(pmax(floor(t * 255) + 1, 1), 256)
    out[ok] <- pal(256)[idx]
    return(list(values = out, guide = NULL))
  }

  out <- rep(scale$na_value %||% "#808080", length(values))
  as_chr <- as.character(values)
  u <- unique(as_chr[!is.na(as_chr)])
  n <- length(u)
  if (n == 0) {
    return(list(values = out, guide = NULL))
  }
  pal <- scale$palette
  cols <- NULL
  if (is.null(pal)) {
    if (exists("hcl.colors", envir = asNamespace("grDevices"), inherits = FALSE)) {
      cols <- grDevices::hcl.colors(n, palette = "Dark 3")
    } else {
      cols <- grDevices::rainbow(n)
    }
  } else {
    cols <- grDevices::colorRampPalette(pal)(n)
  }
  map <- stats::setNames(cols, u)
  idx <- match(as_chr, names(map))
  out[!is.na(idx)] <- map[idx[!is.na(idx)]]

  guide <- list(title = NULL, keys = u, values = unname(map))
  list(values = out, guide = guide)
}

apply_size_scale <- function(values, scale) {
  rng <- scale$range %||% c(0.5, 2)
  out <- rep(NA_real_, length(values))
  ok <- is.finite(values)
  if (!any(ok)) {
    return(out)
  }
  t <- rescale01(values[ok], range(values[ok], na.rm = TRUE))
  out[ok] <- rng[[1]] + t * (rng[[2]] - rng[[1]])
  out
}

apply_alpha_scale <- function(values, scale) {
  rng <- scale$range %||% c(0.2, 1)
  out <- rep(NA_real_, length(values))
  ok <- is.finite(values)
  if (!any(ok)) {
    return(out)
  }
  t <- rescale01(values[ok], range(values[ok], na.rm = TRUE))
  out[ok] <- rng[[1]] + t * (rng[[2]] - rng[[1]])
  pmin(pmax(out, 0), 1)
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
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

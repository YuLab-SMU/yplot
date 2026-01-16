test_that("y_build merges mappings and computes ranges", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(color = "red")

  built <- y_build(p)
  expect_s3_class(built, "yplot_built")
  expect_true(is.numeric(built$ranges$x))
  expect_true(is.numeric(built$ranges$y))

  p2 <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(mapping = y_aes(y = hp))
  built2 <- y_build(p2)
  expect_equal(built2$layers[[1]]$data$x, mtcars$wt)
  expect_equal(built2$layers[[1]]$data$y, mtcars$hp)

  d2 <- transform(mtcars, wt = wt * 2, mpg = mpg * 2)
  p3 <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point() |>
    y_point(data = d2)
  built3 <- y_build(p3)
  expect_equal(built3$ranges$x, range(c(mtcars$wt, d2$wt), na.rm = TRUE))
  expect_equal(built3$ranges$y, range(c(mtcars$mpg, d2$mpg), na.rm = TRUE))
})

test_that("y_build applies default colour scale and produces a discrete guide", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg, colour = factor(cyl))) |>
    y_point()

  built <- y_build(p)
  expect_true(is.character(built$layers[[1]]$data$colour))
  expect_equal(length(built$layers[[1]]$data$colour), nrow(mtcars))
  expect_true(!is.null(built$guides$colour))
  expect_setequal(built$guides$colour$keys, as.character(unique(factor(mtcars$cyl))))
  expect_equal(length(built$guides$colour$values), length(built$guides$colour$keys))
})

test_that("y_build applies continuous colour scale without producing a guide", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg, colour = hp)) |>
    y_point() |>
    y_scale_colour_continuous()

  built <- y_build(p)
  col <- built$layers[[1]]$data$colour
  expect_true(is.character(col))
  expect_equal(length(col), nrow(mtcars))
  expect_true(is.null(built$guides$colour))
  expect_true(all(is.na(col) | grepl("^#[0-9A-Fa-f]{6}$", col)))
})

test_that("y_build handles discrete colour values that are character", {
  d <- transform(mtcars, cyl_chr = as.character(cyl))
  p <- yplot(d, y_aes(x = wt, y = mpg, colour = cyl_chr)) |>
    y_point()

  built <- y_build(p)
  expect_true(is.character(built$layers[[1]]$data$colour))
  expect_true(!is.null(built$guides$colour))
})

test_that("y_build applies size and alpha scales", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg, size = hp, alpha = disp)) |>
    y_point()

  built <- y_build(p)
  sz <- built$layers[[1]]$data$size
  al <- built$layers[[1]]$data$alpha
  expect_true(is.numeric(sz))
  expect_true(is.numeric(al))
  expect_true(all(al >= 0 & al <= 1, na.rm = TRUE))
})

test_that("y_save writes outputs for base, grid, and d3", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(color = "red") |>
    y_line(color = "blue")

  f_base <- tempfile(fileext = ".pdf")
  y_save(p, f_base, backend = "base", open = FALSE)
  expect_true(file.exists(f_base))
  expect_gt(file.info(f_base)$size, 0)

  f_grid <- tempfile(fileext = ".pdf")
  y_save(p, f_grid, backend = "grid", open = FALSE)
  expect_true(file.exists(f_grid))
  expect_gt(file.info(f_grid)$size, 0)

  f_d3 <- tempfile(fileext = ".html")
  out <- y_save(p, f_d3, backend = "d3", open = FALSE)
  expect_true(file.exists(out))
  expect_true(any(grepl("<!DOCTYPE html>", readLines(out, warn = FALSE))))
})

test_that("y_save works with mapped colour on grid", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg, colour = factor(cyl))) |>
    y_point()
  f_grid <- tempfile(fileext = ".pdf")
  y_save(p, f_grid, backend = "grid", open = FALSE)
  expect_true(file.exists(f_grid))
  expect_gt(file.info(f_grid)$size, 0)
})

test_that("y_save works with mapped colour on d3", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg, colour = factor(cyl))) |>
    y_point()
  f_d3 <- tempfile(fileext = ".html")
  out <- y_save(p, f_d3, backend = "d3", open = FALSE)
  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_true(grepl("id=\\\"legend\\\"", html))
})

test_that("print works with grid backend even without an active device", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(color = "red")
  expect_silent(print(p, backend = "grid"))
})

test_that("render_grid draws data grobs", {
  if (!requireNamespace("grid", quietly = TRUE)) {
    skip("grid not installed")
  }

  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(color = "red") |>
    y_line(color = "blue")
  built <- y_build(p)

  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit(grDevices::dev.off(), add = TRUE)

  g <- grid::grid.grabExpr(render_grid(built))

  collect_classes <- function(x) {
    out <- class(x)
    kids <- list()
    if (!is.null(x$children)) {
      kids <- c(kids, as.list(x$children))
    }
    if (!is.null(x$grobs)) {
      kids <- c(kids, as.list(x$grobs))
    }
    for (k in kids) {
      out <- c(out, collect_classes(k))
    }
    out
  }

  classes <- unique(collect_classes(g))
  expect_true(any(classes %in% c("points", "polyline")))
})

test_that("y_build supports stat_bin via y_histogram", {
  p <- yplot(mtcars, y_aes(x = wt)) |>
    y_histogram(bins = 10)
  built <- y_build(p)
  expect_equal(built$layers[[1]]$geom, "bar")
  df <- built$layers[[1]]$data
  expect_true(all(c("xmin", "xmax", "ymin", "ymax") %in% names(df)))
  expect_true(all(is.finite(df$xmin)))
  expect_true(all(is.finite(df$xmax)))
  expect_true(all(is.finite(df$ymax)))
})

test_that("y_build supports stat_smooth via y_smooth", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_smooth(span = 0.8, n = 50)
  built <- y_build(p)
  expect_equal(built$layers[[1]]$geom, "line")
  df <- built$layers[[1]]$data
  expect_true(is.numeric(df$x))
  expect_true(is.numeric(df$y))
  expect_equal(nrow(df), 50)
})

test_that("y_build supports position_jitter deterministically", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point(position = y_position_jitter(width = 0.1, height = 0.2, seed = 1))
  b1 <- y_build(p)
  b2 <- y_build(p)
  expect_equal(b1$layers[[1]]$data$x, b2$layers[[1]]$data$x)
  expect_equal(b1$layers[[1]]$data$y, b2$layers[[1]]$data$y)
  expect_true(any(b1$layers[[1]]$data$x != mtcars$wt))
  expect_true(any(b1$layers[[1]]$data$y != mtcars$mpg))
})

test_that("y_save works with histogram on base, grid, and d3", {
  p <- yplot(mtcars, y_aes(x = wt)) |>
    y_histogram(bins = 10, fill = "grey70")

  f_base <- tempfile(fileext = ".pdf")
  y_save(p, f_base, backend = "base", open = FALSE)
  expect_true(file.exists(f_base))
  expect_gt(file.info(f_base)$size, 0)

  f_grid <- tempfile(fileext = ".pdf")
  y_save(p, f_grid, backend = "grid", open = FALSE)
  expect_true(file.exists(f_grid))
  expect_gt(file.info(f_grid)$size, 0)

  f_d3 <- tempfile(fileext = ".html")
  out <- y_save(p, f_d3, backend = "d3", open = FALSE)
  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_true(grepl("append\\(\\\"rect\\\"\\)", html))
})

test_that("y_build supports coord_cartesian range override", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point() |>
    y_coord_cartesian(xlim = c(2, 6), ylim = c(10, 35))
  built <- y_build(p)
  expect_equal(built$ranges$x, c(2, 6))
  expect_equal(built$ranges$y, c(10, 35))
})

test_that("d3 backend respects coord_cartesian clip option", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point() |>
    y_coord_cartesian(xlim = c(2, 6), ylim = c(10, 35), clip = FALSE)
  f_d3 <- tempfile(fileext = ".html")
  out <- y_save(p, f_d3, backend = "d3", open = FALSE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("clip-path", html, fixed = TRUE))
})

test_that("y_build supports facet_wrap panels", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point() |>
    y_facet_wrap(~cyl, ncol = 2)
  built <- y_build(p)
  expect_true(!is.null(built$panels))
  expect_true(length(built$panels) >= 3)
  expect_equal(built$facet$var, "cyl")
  expect_equal(built$facet$ncol, 2)
})

test_that("y_save works with facet_wrap on base, grid, and d3", {
  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point() |>
    y_facet_wrap(~cyl, ncol = 2)

  f_base <- tempfile(fileext = ".pdf")
  y_save(p, f_base, backend = "base", open = FALSE)
  expect_true(file.exists(f_base))
  expect_gt(file.info(f_base)$size, 0)

  f_grid <- tempfile(fileext = ".pdf")
  y_save(p, f_grid, backend = "grid", open = FALSE)
  expect_true(file.exists(f_grid))
  expect_gt(file.info(f_grid)$size, 0)

  f_d3 <- tempfile(fileext = ".html")
  out <- y_save(p, f_d3, backend = "d3", open = FALSE)
  expect_true(file.exists(out))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_true(grepl("const panels", html))
})

test_that("yplot_register_backend dispatches in print and y_save", {
  called <- FALSE
  yplot_register_backend(
    "test_backend",
    list(
      render = function(plot, ...) {
        called <<- TRUE
        invisible(NULL)
      }
    ),
    overwrite = TRUE
  )

  p <- yplot(mtcars, y_aes(x = wt, y = mpg)) |>
    y_point()
  print(p, backend = "test_backend")
  expect_true(called)

  yplot_register_backend(
    "test_file_backend",
    list(
      render = function(plot, file = NULL, open = FALSE, ...) {
        if (is.null(file) || is.na(file) || !nzchar(file)) {
          stop("file is required")
        }
        writeLines("ok", file)
        file
      }
    ),
    overwrite = TRUE
  )
  f <- tempfile(fileext = ".txt")
  out <- y_save(p, f, backend = "test_file_backend", open = FALSE)
  expect_true(file.exists(out))
  expect_equal(readLines(out, warn = FALSE), "ok")

  yplot:::.yplot_unregister_backend("test_backend")
  yplot:::.yplot_unregister_backend("test_file_backend")
})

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

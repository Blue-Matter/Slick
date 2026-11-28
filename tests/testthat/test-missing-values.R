test_that("plotQuilt handles a performance indicator with no values", {
  data("WSKJ", package = "Slick")
  slick <- WSKJ
  slick@Quilt@Value[1, 1, 1] <- NA_real_

  expect_no_error(plotQuilt(slick))

  slick <- WSKJ
  slick@Quilt@Value[, , 1] <- NA_real_

  expect_no_error(plotQuilt(slick))
})

test_that("plotSpider handles missing performance indicator values", {
  data("WSKJ", package = "Slick")
  slick <- WSKJ
  slick@Spider@Value[, , 1] <- NA_real_

  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file, family = "Helvetica")
  graphics::par(family = "Helvetica")
  on.exit({
    grDevices::dev.off()
    unlink(file)
  }, add = TRUE)

  expect_no_error(plotSpider(slick))
  expect_no_error(plotSpider(slick, byOM = TRUE))
  expect_no_error(plotSpider(slick, relScale = TRUE))
})

test_that("normalizing missing indicator values preserves missingness", {
  expect_equal(Slick:::normalize(c(1, NA_real_, 2)), c(0, NA_real_, 1))
})

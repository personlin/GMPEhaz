test_that("LL08 reproduces the rock PGA equation and site boundary", {
  x <- LL08Rock(6, 20, 10, 0, 0)
  expected <- -2.500 + 1.205 * 6 - 1.905 * log(20 + 0.51552 * exp(0.63255 * 6)) +
    0.0075 * 10
  expect_length(x, 9)
  expect_equal(as.numeric(x$lnY) - 6.89, expected, tolerance = 1e-6)
  expect_equal(as.numeric(x$sigma), 0.5268, tolerance = 1e-6)
  expect_equal(LL08(6, 20, 10, 0, 0, 361), x)
  expect_equal(LL08(6, 20, 10, 0, 0, 360), LL08Soil(6, 20, 10, 0, 0))
  expect_equal(as.numeric(LL08Rock(6, 20, 10, 1, 0)$lnY - x$lnY),
               0.275, tolerance = 2e-6)
})

test_that("interpolation uses log period without changing table knots", {
  p <- c(0.2, 0.24)
  before <- lapply(p, function(t) LL08Rock(6, 20, 10, 0, t))
  mid <- LL08Rock(6, 20, 10, 0, sqrt(prod(p)))
  expect_equal(mid$iflag, 1L)
  for (field in c("lnY", "sigma")) {
    expect_equal(as.numeric(mid[[field]]), mean(vapply(before, "[[", 0, field)),
                 tolerance = 1e-6)
  }
  expect_identical(lapply(p, function(t) LL08Rock(6, 20, 10, 0, t)), before)
})

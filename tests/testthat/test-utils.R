test_that("range queries preserve order and distinguish PGA only", {
  prd <- get.GMPE.prd(c("ASK14", "Cru.Com.017", "Loh96", "ASK14"))
  expect_named(prd, c("period.min", "period.max"))
  expect_equal(prd$period.max, c(10, 2, NA, 10))
  for (x in list(NA_character_, "", "LL08.E04", character(), "unknown"))
    expect_error(get.GMPE.prd(x))
})

test_that("batch calls pair inputs strictly and retain native log predictions", {
  x <- predict_gmpe("LL08Rock", Mag = c(6, 7), Rrup = 20, depth = 10,
                    ftype = 0, Prd = c(0, 0.2))
  ref <- LL08Rock(7, 20, 10, 0, 0.2)
  expect_equal(x$lnY[2], as.numeric(ref$lnY))
  expect_equal(x$median_g, exp(x$lnY - 6.89))
  expect_error(predict_gmpe("Loh96", Mag = 5:6, Rrup = 1:4), "length")
  expect_error(predict_gmpe("Loh96", Mag = 6, Rrup = numeric()), "length")
  expect_error(predict_gmpe("Loh96", M = 6, Rrup = 20), "Unknown input")
  expect_error(predict_gmpe("Loh96", Mag = 6, Mag = 7), "once")
  expect_error(predict_gmpe("Loh96", Mag = 6), "Rrup")
  expect_error(predict_gmpe("Loh96", Mag = 6, Rrup = c(5, -2)), "row 2")
  expect_error(predict_gmpe("system", Mag = 6), "Unknown GMPE")
})

test_that("legacy attenuation supports one row and model-specific inputs", {
  x <- atten2("LL08Rock", 0, 6, 20, depth = 10)
  expect_equal(nrow(x), 1L)
  expect_equal(x$lnY, 0.09467912, tolerance = 1e-5)
  expect_equal(nrow(atten2("LL08Soil", c(0, 0.1), 6, 20, depth = 10)), 2L)
  expect_equal(atten2("Loh96", 0, 6, 20)$lnY, as.numeric(exp(Loh96(6, 20)$lnY - 6.89)))
  expect_error(atten2("Loh96", 1, 6, 20), "PGA only")
  expect_error(atten2("ASK14", 0, 6, 20), "Missing input")
  expect_error(atten2("BSSA14", -1, 6, Rjb = 20), "non-negative")
  a <- atten2("ASK14", 0, 6, 20, Ztor = 2, Rjb = 20, Dip = 90,
              rupwidth = 10, Z1.0 = 0.5, Rx = 20, Ry0 = 0)
  expect_equal(a$Ztor, 2)
  expect_equal(atten2("Camp03H", 0, 6, Rjb = 20, Rseis = 20, RV = 1,
                      Svfs = 0, Ssr = 0, Sfr = 0, Fth = 0)$Frv, 1)
})

test_that("plots handle a single point, zero period and zero distance", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_silent(atten2("Loh96", 0, 6, 20, plot = TRUE))
  expect_silent(atten2("LL08Rock", c(0, 0.1, 1), 6, 20, depth = 10, plot = TRUE))
  expect_silent(atten2("Loh96", 0, 6, c(0, 10), plot = TRUE))
  expect_silent(atten2("LL08", 0, 6, 20, depth = 10, Vs30 = c(200, 760), plot = TRUE))
  expect_silent(atten2("Camp03H", 0, 6, Rjb = 20, Rseis = c(20, 25),
                       Svfs = 0, Ssr = 0, Sfr = 0, Fth = 0, plot = TRUE))
})

test_that("Loh96 batch results agree with the closed-form PGA equation", {
  m <- c(5, 6.5, 7)
  r <- c(40, 25, 10)
  x <- predict_gmpe("Loh96", Mag = m, Rrup = r)
  expected <- -3.601 + 1.1158 * m - 1.6471 * log(r + 0.141 * exp(0.656 * m))
  expect_equal(x$median_g, exp(expected), tolerance = 1e-6)
  expect_equal(x$sigma, rep(0.617, 3), tolerance = 1e-6)
})

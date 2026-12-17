test_that("CY08 sends exactly two residual outputs after Rx", {
  x <- CY08(6, 20, 20, 0, 760, 90, 0, 0, 0.5, 1, 0, 20)
  expect_identical(x$regionflag, 0L)
  expect_equal(as.numeric(x$phi), 0.515176, tolerance = 1e-5)
  expect_equal(as.numeric(x$tau), 0.302750, tolerance = 1e-5)
  expect_equal(x$sigma^2, x$phi^2 + x$tau^2, tolerance = 1e-6)
  expect_error(CY08(6, 20, 20, 0, 760, 90, 0, 0, 0.5, 1, 0, 20, 1), "regionflag")
})

test_that("Taiwan Bindi models use their own tabulated log sigma", {
  expect_equal(as.numeric(BI14.tw.B01(6, 20)$sigma), 0.569082801, tolerance = 1e-6)
  expect_equal(as.numeric(BI14.tw.C01(6, 20)$sigma), 0.745772773, tolerance = 1e-6)
  expect_equal(as.numeric(BI14.tw.B01(6, 20, 3)$sigma), 0.579310532, tolerance = 1e-6)
  expect_equal(as.numeric(BI14.tw.C01(6, 20, 3)$sigma), 0.829789498, tolerance = 1e-6)
})

test_that("Camp03H passes integer flags to the hanging-wall branch", {
  x <- Camp03H(7, 2, 4, 0.1, 1, 0, 0, 1, 0, 1)
  y <- Camp03H(7, 2, 4, 0.1, 1, 0, 0, 1, 0, 0)
  expect_identical(x$hwflag, 1L)
  expect_identical(x$iflag, 0L)
  expect_false(isTRUE(all.equal(x$lnY, y$lnY)))
})

test_that("selectors match their component equations", {
  expect_equal(Zh16Sub(6, 20, sourceclass = 1)$lnY, Zh16Inter(6, 20)$lnY)
  expect_equal(Zh16Sub(6, 20, sourceclass = 2)$lnY, Zh16Slab(6, 20)$lnY)
  expect_equal(Lin11(6, 20, 0, 1, 360), Lin11Soil(6, 20, 0, 1))
  expect_equal(Lin11(6, 20, 0, 0, 400), Lin11Rock(6, 20, 0, 0))
})

test_that("unsafe scalar inputs are rejected before native calls", {
  for (bad in list(NULL, numeric(), c(5, 6), Inf, NA_real_, NaN, "6", 1e42))
    expect_error(LL08Rock(bad, 20, 10, 0, 0), "Mag")
  expect_error(LL08Rock(6, -5, 10, 0, 0), "Rrup")
  expect_error(LL08Rock(6, 20, 10, 2, 0), "ftype")
  expect_error(LL08Rock(6, 20, 10, 0, -1), "Period")
  expect_error(NCREE2011(6, 20, 0.005), "Period")
  expect_error(BSSA14.tw.E02(6, 20, 8, 760, 0, 0.5), "7.5")
  expect_error(Lin11(6, 20, 0, 0.5), "hwflag")
  expect_error(Zh16Sub(6, 20, sourceclass = 0), "sourceclass")
  expect_error(Zh06(6, 20, sclass = 5), "sclass")
  expect_error(AB03(6, 20, 0, 0, 10, Sc = 1, Sd = 1), "site class")
  expect_error(BSSA14(6, 20, 0, 0, Z1.0 = 1), "Vs30")
})

test_that("regional BC Hydro medians exclude the undefined Cascadia term", {
  pga <- function(fun) as.numeric(fun(6, 20, 0, 0, 760, 1, 10, 20)$lnY)
  expect_equal(pga(BCHydroSub2018Global), 4.585978, tolerance = 1e-5)
  expect_equal(pga(BCHydroSub2018SouthAM), 4.545904, tolerance = 1e-5)
  expect_equal(pga(BCHydroSub2018TW), 3.721447, tolerance = 1e-5)
})

test_that("Phung residuals correspond to the variance actually returned", {
  a <- PhungCru17(6, 40, 0.333, 450, 45, 25, 0, 0.5, Vs30_class = 0)
  b <- PhungCru18(6, 20, 20, 20, 0.333, 760, 90, 0, 0, 0.5)
  for (x in list(a, b)) {
    expect_equal(x$sigma^2, x$phi^2 + x$tau^2, tolerance = 1e-6)
  }
})

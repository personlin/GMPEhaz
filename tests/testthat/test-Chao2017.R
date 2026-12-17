test_that("Chao2017 resets the high-magnitude switch for small crustal events", {
  x <- predict_gmpe("Chao2017", Mag = c(4.5, 8, 4.5), Rrup = 35, Prd = 0,
                    ftype = 0, Vs30 = 250, Ztor = 2, Z1.0 = 0.05)
  expect_equal(x$lnY[c(1, 3)], rep(2.000139, 2), tolerance = 1e-5)
})

test_that("Chao predictions have finite basin terms and distinct special codes", {
  x <- Chao2017(4, 15.8489, 0.01, 0, 180, 1, 14.17, 0.352866, 1, 0)
  expect_length(x, 16)
  expect_lt(abs(exp(x$lnY - 6.89) - 0.041), 0.001)
  expect_error(Chao2017(6, 20, Z1.0 = 0), "Z1.0")
  expect_error(Chao2018(6, 20, Z1.0 = -1), "Z1.0")
  for (model in c("Chao2017", "Chao2018")) {
    x <- predict_gmpe(model, Mag = 6, Rrup = 20, Prd = c(0, -2))
    expect_true(is.finite(x$median_g[1]))
    expect_true(is.na(x$median_g[2]))
  }
  expect_equal(GMPEhaz.model$special.measure[match(c("Chao2017", "Chao2018"),
                                                  GMPEhaz.model$name)],
               c("PGAraw,max", "PGV"))
})

test_that("the catalogue covers the public model API and native registry", {
  exports <- getNamespaceExports("GMPEhaz")
  functions <- exports[vapply(exports, function(x) {
    is.function(getExportedValue("GMPEhaz", x))
  }, logical(1))]
  expect_setequal(GMPEhaz.model$name,
                  setdiff(functions, c("predict_gmpe", "get.GMPE.prd", "atten2")))
  expect_false(anyDuplicated(GMPEhaz.model$name) > 0)
  native <- getDLLRegisteredRoutines("GMPEhaz")$.Fortran
  expect_setequal(tolower(unlist(strsplit(GMPEhaz.model$fortran_name, ", "))),
                  names(native))
  expect_true(all(diff(periods.T) > 0))
})

test_that("every model evaluates PGA, both bounds and an intermediate period", {
  inputs <- list(Mag = 6, Rrup = 20, Rjb = 20, depth = 10, Rhypo = 25,
                 Rseis = 20, Dip = 90, Ztor = 0, Z1.0 = 0.5, Z1.5 = 1,
                 Z2.5 = 1.5, Vs30 = 760, rupwidth = 10, Rx = 20, Ry0 = 0,
                 ftype = 0, Prd = 0, Svfs = 0, Ssr = 0, Sfr = 0, Frv = 0, Fth = 0)
  for (i in seq_len(nrow(GMPEhaz.model))) {
    m <- GMPEhaz.model[i, ]
    n <- m$name
    fn <- getExportedValue("GMPEhaz", n)
    keys <- names(formals(fn))
    expect_identical(getExportedValue("GMPEhaz", paste0("cnames.", n)), keys)
    a <- inputs[intersect(keys, names(inputs))]
    if ("Prd" %in% keys) {
      periods <- c(0, m$period.min, 0.333, m$period.max, m$special.period)
      a$Prd <- periods[!is.na(periods)]
    }
    x <- do.call(predict_gmpe, c(list(model = n), a))
    expect_true(all(is.finite(x$lnY) & is.finite(x$sigma) & x$sigma > 0), info = n)
    expect_true(all(is.finite(x$median_g[!is.na(x$median_g)])), info = n)
    if ("Prd" %in% keys) {
      expect_equal(x$specT, a$Prd, tolerance = 1e-6)
      expect_identical(is.na(x$median_g), a$Prd < 0)
      a$Prd <- m$period.max + 0.01
      expect_error(do.call(fn, a), "Period out of range")
    }
  }
})

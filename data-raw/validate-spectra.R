# Development check for order-dependent Fortran data and compiler differences.
# Source this after installing the package. To compare two builds, save
# 'spectra' from the first session with saveRDS() and use all.equal() on
# the second session's output. The inputs exercise code paths, not the
# calibration domains of the equations.
library(GMPEhaz)

check_spectrum <- function(model) {
  limits <- get.GMPE.prd(model)
  inputs <- list(Mag = 6, Rrup = 20, Rjb = 20, depth = 10, Rhypo = 25,
                 Rseis = 20, Dip = 90, Ztor = 0, Z1.0 = 0.5, Z1.5 = 1,
                 Z2.5 = 1.5, Vs30 = 760, rupwidth = 10, Rx = 20, Ry0 = 0,
                 ftype = 0, Svfs = 0, Ssr = 0, Sfr = 0, Frv = 0, Fth = 0)
  fields <- names(formals(getExportedValue("GMPEhaz", model)))
  args <- inputs[intersect(names(inputs), fields)]
  if ("Prd" %in% fields) {
    grid <- periods.T[periods.T >= limits$period.min & periods.T <= limits$period.max]
    args$Prd <- sort(unique(c(0, limits$period.min, grid, limits$period.max)))
  }
  run <- function(args) do.call(predict_gmpe, c(list(model = model), args))
  forward <- run(args)
  if (any(!is.finite(as.matrix(forward))) || any(forward$median_g <= 0))
    stop("Invalid acceleration or non-finite result from ", model)
  if ("Prd" %in% fields) {
    args$Prd <- rev(args$Prd)
    backward <- run(args)
    backward <- backward[rev(seq_len(nrow(backward))), , drop = FALSE]
    rownames(backward) <- NULL
    difference <- all.equal(forward, backward, tolerance = 1e-6)
    if (!isTRUE(difference))
      stop(model, " depends on the order of periods. ", paste(difference, collapse = " "))
  }
  forward
}

spectra <- lapply(GMPEhaz.model$name, check_spectrum)
names(spectra) <- GMPEhaz.model$name
message(length(spectra), " functions, ", sum(vapply(spectra, nrow, integer(1))),
        " acceleration predictions including PGA.")

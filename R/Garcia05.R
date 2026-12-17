#' Garcia et al. (2005)
#'
#' Estimate ground motion and log standard deviation for one intraslab earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.04 to 5 seconds for spectral
#'   acceleration.
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{depth}.
#'
#' @references
#' Garcia, D., Singh, S. K., Herraiz, M., Ordaz, M., and Pacheco, J. F. (2005).
#'   Inslab Earthquakes of Central Mexico: Peak Ground-Motion Parameters and
#'   Response Spectra. Bulletin of the Seismological Society of America, 95(6),
#'   2272-2282. \doi{10.1785/0120050072}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Garcia05(Mag = 6, Rrup = 20, Prd = 0, depth = 35)
#'
#' @export
Garcia05 <- function(Mag, Rrup, Prd, depth) {
  check_inputs("Garcia05", environment())
  retvals <- .Fortran("GarciaH05", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                      depth=as.single(depth))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "depth")
  check_result(retvals)
}

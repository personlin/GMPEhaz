#' Atkinson and Boore (2003)
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. Select at most one site flag. Three zero
#'   flags denote the class B reference.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.04 to 3 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param depth Hypocentral depth below the surface (km).
#' @param Sc Site class C indicator (0 or 1).
#' @param Sd Site class D indicator (0 or 1).
#' @param Se Site class E indicator (0 or 1).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{specT}, \code{period}, \code{iflag}, \code{ftype}, \code{depth},
#'   \code{Sc}, \code{Sd}, \code{Se}.
#'
#' @references
#' Atkinson, G., and D. Boore (2003), Empirical ground-motion relations for
#'   subduction-zone earthquakes and their application to Cascadia and other
#'   regions, Bulletin of the Seismological Society of America, 93(4), 1703-1729.
#'   \doi{10.1785/0120020156}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' AB03(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, depth = 10, Sc = 0, Sd = 0,
#'      Se = 0)
#'
#' @export
AB03 <- function(Mag, Rrup, Prd, ftype=0, depth, Sc=0, Sd=0, Se=0) {
  check_inputs("AB03", environment())
  retvals <- .Fortran("r_ab03", mag=as.single(Mag), rupdist=as.single(Rrup), lnY=as.single(0.1),
                      sigma=as.single(0), specT=as.single(Prd),
                      period=as.single(0), iflag=as.integer(0),
                      ftype=as.single(ftype), depth=as.single(depth), Sc=as.single(Sc), Sd=as.single(Sd),
                      Se=as.single(Se))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "specT", "period", "iflag", "ftype", "depth",
                      "Sc", "Sd", "Se")
  check_result(retvals)
}

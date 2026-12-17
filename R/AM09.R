#' Atkinson and Macias (2009)
#'
#' Estimate ground motion and log standard deviation for one subduction interface
#'   earthquake scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{specT}, \code{period}, \code{iflag}.
#'
#' @references
#' Atkinson, G. M., and Macias, M. (2009). Predicted Ground Motions for Great
#'   Interface Earthquakes in the Cascadia Subduction Zone. Bulletin of the
#'   Seismological Society of America, 99(3), 1552-1578. \doi{10.1785/0120080147}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' AM09(Mag = 6, Rrup = 20, Prd = 0)
#'
#' @export
AM09 <- function(Mag, Rrup, Prd) {
  check_inputs("AM09", environment())
  retvals <- .Fortran("AM09_Cas", mag=as.single(Mag), rupDist=as.single(Rrup), lnY=as.single(0.1),
                      sigma=as.single(0), specT=as.single(Prd),
                      period=as.single(0), iflag=as.integer(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "specT", "period", "iflag")
  check_result(retvals)
}

#' Kanno et al. (2006)
#'
#' Estimate ground motion and log standard deviation for one crustal, interface
#'   or intraslab earthquake scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.05 to 5 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{depth}.
#'
#' @references
#' Kanno, T., A. Narita, N. Morikawa, H. Fujiwara, and Y. Fukushima (2006), A new
#'   attenuation relation for strong ground motion in Japan based on recorded data,
#'   Bulletin of the Seismological Society of America, 96(3), 879-897.
#'   \doi{10.1785/0120050138}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Kanno06(Mag = 6, Rrup = 20, Prd = 0, Vs30 = 760, depth = 10)
#'
#' @export
Kanno06 <- function(Mag, Rrup, Prd, Vs30, depth) {
  check_inputs("Kanno06", environment())
  retvals <- .Fortran("kanno2006", mag=as.single(Mag), Rrup=as.single(Rrup), specT=as.single(Prd),
                      period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), vs30=as.single(Vs30), depth=as.single(depth))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "Vs30", "depth")
  check_result(retvals)
}

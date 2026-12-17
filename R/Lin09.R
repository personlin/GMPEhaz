#' Lin (2009)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{Vs30}, \code{iflag}, \code{ftype}.
#'
#' @references
#' Lin, P.-S. (2009). Ground-motion attenuation relationship and path-effect study
#'   using Taiwan data set, Ph.D. Thesis, National Central University, Taiwan (in
#'   Chinese).
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Lin09(Mag = 6, Rrup = 20, Prd = 0, Vs30 = 760, ftype = 0)
#'
#' @export
Lin09 <- function(Mag, Rrup, Prd, Vs30=760, ftype){
  check_inputs("Lin09", environment())
  retvals <- .Fortran("Lin2009", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period1=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      vs=as.single(Vs30), iflag=as.integer(0), ftype=as.single(ftype))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "Vs30", "iflag", "ftype")
  check_result(retvals)
}

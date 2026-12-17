#' Kale et al. (2015)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 4 seconds for spectral
#'   acceleration. The special code -1 selects PGV.
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param regionflag 0 for Turkey, 1 for Iran.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. Negative codes return
#'   native values. Do not apply the acceleration conversion to them. \code{iflag}
#'   is the native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rjb}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{ftype}, \code{Vs30},
#'   \code{pgaref}, \code{regionflag}.
#'
#' @references
#' Kale, O., S. Akkar, A. Ansari, and H. Hamzehloo (2015), A ground-Motion
#'   predictive model for Iran and Turkey for horizontal PGA, PGV, and 5\% Damped
#'   Response Spectrum: Investigation of Possible Regional Effects, Bulletin of the
#'   Seismological Society of America, 105(2A), 963-980. \doi{10.1785/0120140134}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' KAAH15(Mag = 6, Rjb = 20, Prd = 0, ftype = 0, Vs30 = 760, regionflag = 0)
#'
#' @export
KAAH15 <- function(Mag, Rjb, Prd=0, ftype=0, Vs30=760, regionflag=0){
  check_inputs("KAAH15", environment())
  retvals <- .Fortran("KAAH_2015", mag=as.single(Mag), Rbjf=as.single(Rjb), specT=as.single(Prd),
                      period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), vs=as.single(Vs30), ftype=as.single(ftype),
                      pgaref=as.single(0.0), region=as.integer(regionflag))
  names(retvals) <- c("mag", "Rjb", "specT", "period", "lnY", "sigma", "iflag", "ftype", "Vs30",
                      "pgaref", "regionflag")
  check_result(retvals)
}

#' Akkar, Sandikkaya and Bommer (2014), Taiwan C01
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The suffix identifies a Taiwan coefficient set. The cited paper
#'   describes the parent model.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 4 seconds for spectral
#'   acceleration.
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rjb}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{ftype}, \code{Vs30}, \code{phi},
#'   \code{tau}.
#'
#' @references
#' Akkar, S., M. A. Sandikkaya, and J. J. Bommer (2014), Empirical ground-motion
#'   models for point- and extended-source crustal earthquake scenarios in Europe
#'   and the Middle East, Bulletin of Earthquake Engineering, Volume 12, Issue 1, pp
#'   359-387. \doi{10.1007/s10518-013-9461-4}
#'
#' @seealso \code{\link{ASB14}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' ASB14.tw.C01(Mag = 6, Rjb = 20, Prd = 0, ftype = 0, Vs30 = 760)
#'
#' @export
ASB14.tw.C01 <- function(Mag, Rjb, Prd=0, ftype=0, Vs30=760){
  check_inputs("ASB14.tw.C01", environment())
  retvals <- .Fortran("S04_ASB14_TW_C01", mag=as.single(Mag), Rbjf=as.single(Rjb), specT=as.single(Prd),
                      period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), ftype=as.single(ftype), vs=as.single(Vs30),
                      phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "Rjb", "specT", "period", "lnY", "sigma", "iflag", "ftype", "Vs30",
                      "phi", "tau")
  check_result(retvals)
}

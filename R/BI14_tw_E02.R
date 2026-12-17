#' Bindi et al. (2014), Taiwan E02
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The suffix identifies a Taiwan coefficient set. The cited paper
#'   describes the parent model. The reported sigma uses the tabulated residual
#'   term. It need not equal the quadrature sum of phi and tau.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 3 seconds for spectral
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
#'   Returned fields are \code{mag}, \code{Rjb}, \code{ftype}, \code{specT},
#'   \code{period}, \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{phi},
#'   \code{tau}.
#'
#' @references
#' Bindi, D., M. Massa, L. Luzi, G. Ameri, F. Pacor, R. Puglia, and P. Augliera
#'   (2014), Pan-European ground-motion prediction equations for the average
#'   horizontal component of PGA, PGV, and 5\%-damped PSA at spectral periods up to
#'   3.0 s using the RESORCE dataset, Bulletin of Earthquake Engineering, 12(1),
#'   391-430. \doi{10.1007/s10518-013-9525-5}
#'
#' @seealso \code{\link{BI14}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' BI14.tw.E02(Mag = 6, Rjb = 20, Prd = 0, ftype = 0, Vs30 = 760)
#'
#' @export
BI14.tw.E02 <- function(Mag, Rjb, Prd=0, ftype=0, Vs30=760){
  check_inputs("BI14.tw.E02", environment())
  retvals <- .Fortran("S04_Bindi14_TW_E02", mag=as.single(Mag), jbDist=as.single(Rjb), ftype=as.single(ftype),
                      specT=as.single(Prd), period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), vs=as.single(Vs30), phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "Rjb", "ftype", "specT", "period", "lnY", "sigma", "iflag", "Vs30",
                      "phi", "tau")
  check_result(retvals)
}

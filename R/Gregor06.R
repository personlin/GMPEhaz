#' Gregor et al. (2006)
#'
#' Estimate ground motion and log standard deviation for one subduction interface
#'   earthquake scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.02 to 5 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{specT}, \code{Vs30}, \code{period}, \code{iflag}.
#'
#' @references
#' Gregor, N., W. Silva, I. Wong, and R. Youngs (2006), Updated response spectral
#'   attenuation relationship for Cascadia subduction zone megathrust earthquake,
#'   Seismological Research Letters, 77(2), 325-326.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Gregor06(Mag = 6, Rrup = 20, Prd = 0, Vs30 = 760)
#'
#' @export
Gregor06 <- function(Mag, Rrup, Prd, Vs30) {
  check_inputs("Gregor06", environment())
  retvals <- .Fortran("r_gregor06cas", mag=as.single(Mag), rupdist=as.single(Rrup), lnY=as.single(0.1),
                      sigma=as.single(0), specT=as.single(Prd), vs30=as.single(Vs30),
                      period=as.single(0), iflag=as.integer(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "specT", "Vs30", "period", "iflag")
  check_result(retvals)
}

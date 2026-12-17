#' Graizer and Kalkan
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The native routine is named GK_Nov2012. Verify its coefficients
#'   before comparing with the later GK15 paper.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param q0 Regional quality factor at 1 Hz, a positive number.
#' @param Z1.5 Depth (km) to the 1.5 km/s shear-wave velocity horizon.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{ftype},
#'   \code{period}, \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{q0},
#'   \code{Z1.5}.
#'
#' @references
#' Graizer and E. Kalkan.(2016) Summary of the GK15 ground-motion prediction
#'   equation for horizontal PGA and 5\% damped PSA from shallow crustal continental
#'   earthquakes. Bulletin of the Seismological Society of America, 106(2), 687-707.
#'   \doi{10.1785/0120150194}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' GK16(Mag = 6, Rrup = 20, ftype = 0, Prd = 0, Vs30 = 760, q0 = 150,
#'      Z1.5 = 1)
#'
#' @export
GK16 <- function(Mag, Rrup, ftype=0, Prd, Vs30=760, q0=150, Z1.5){
  check_inputs("GK16", environment())
  retvals <- .Fortran("GK_Nov2012", mag=as.single(Mag), Rrup=as.single(Rrup),  specT=as.single(Prd),
                      ftype=as.single(ftype), period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), vs=as.single(Vs30), q0=as.single(q0), depthvs15=as.single(Z1.5))
  names(retvals) <- c("mag", "Rrup", "specT", "ftype", "period", "lnY", "sigma", "iflag", "Vs30",
                      "q0", "Z1.5")
  check_result(retvals)
}

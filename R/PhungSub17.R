#' Phung et al. (2017), subduction
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. The year identifies the bundled
#'   implementation. The related 2020 publication may use different coefficients.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon. Must be
#'   positive.
#' @param Ztor Depth to the top of the rupture (km).
#' @param regionflag 0 Japan, 1 Taiwan.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Vs30}, \code{Z1.0},
#'   \code{Ztor}, \code{lnY}, \code{sigma}, \code{specT}, \code{period},
#'   \code{iflag}, \code{regionflag}, \code{ftype}.
#'
#' @references
#' Phung, V.-B., et al. (2020). Ground motion prediction equation for Taiwan
#'   subduction zone earthquakes. Earthquake Spectra. \doi{10.1177/8755293020906829}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' PhungSub17(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Vs30 = 760, Z1.0 = 0.5,
#'            Ztor = 0, regionflag = 1)
#'
#' @export
PhungSub17 <- function(Mag, Rrup, Prd, ftype=0, Vs30, Z1.0, Ztor, regionflag=1) {
  check_inputs("PhungSub17", environment())
  retvals <- .Fortran("S04_PhungSub2017", mag=as.single(Mag), rRup=as.single(Rrup),
                      vs30=as.single(Vs30), Z10=as.single(Z1.0), ZTor=as.single(Ztor), lnY=as.single(0.1),
                        sigma=as.single(0), specT=as.single(Prd), period2=as.single(0),
                        iflag=as.integer(0), regionflag=as.integer(regionflag), ftype=as.single(ftype))
  names(retvals) <- c("mag", "Rrup", "Vs30", "Z1.0", "Ztor", "lnY", "sigma", "specT",
                      "period", "iflag", "regionflag", "ftype")
  check_result(retvals)
}

#' Phung et al. (2018), crustal
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The year identifies the bundled implementation. The related 2020
#'   publication may use different coefficients.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Rx Signed horizontal distance perpendicular to the top edge of the rupture
#'   (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param Ztor Depth to the top of the rupture (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon.
#' @param Vs30_class Use 1 for a measured Vs30 and 0 for an estimated value.
#' @param regionflag Use 1 for Taiwan or 0 to disable its basin term.
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Rjb}, \code{specT},
#'   \code{period}, \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{dip},
#'   \code{Ztor}, \code{ftype}, \code{Z1.0}, \code{vs30_class}, \code{regionflag},
#'   \code{phi}, \code{tau}, \code{hwflag}, \code{Rx}.
#'
#' @references
#' Phung, V.-B., et al. (2020). Ground motion prediction equation for crustal
#'   earthquakes in Taiwan. Earthquake Spectra. \doi{10.1177/8755293020919415}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' PhungCru18(Mag = 6, Rrup = 20, Rjb = 20, Rx = 20, Prd = 0, Vs30 = 760,
#'            Dip = 90, Ztor = 0, ftype = 0, Z1.0 = 0.5, Vs30_class = 1,
#'            regionflag = 1, hwflag = 0)
#'
#' @export
PhungCru18 <- function(Mag, Rrup, Rjb, Rx, Prd, Vs30, Dip, Ztor, ftype=0, Z1.0, Vs30_class=1,
                       regionflag=1, hwflag=0){
  check_inputs("PhungCru18", environment())
  retvals <- .Fortran("S04_PhungCrust2018", m=as.single(Mag), Rrup=as.single(Rrup), Rbjf=as.single(Rjb), specT=as.single(Prd),
                      period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                      vs=as.single(Vs30), Delta=as.single(Dip), DTor=as.single(Ztor), Ftype=as.single(ftype),
                      depthvs10=as.single(Z1.0), vs30_class=as.integer(Vs30_class),
                      regionflag=as.integer(regionflag), phi=as.single(0.0), tau=as.single(0.0), HWflag=as.integer(hwflag),
                      Rx = as.single(Rx))

  names(retvals) <- c("mag", "Rrup", "Rjb","specT", "period", "lnY", "sigma", "iflag", "Vs30",
                      "dip", "Ztor", "ftype", "Z1.0", "vs30_class", "regionflag", "phi", "tau", "hwflag", "Rx")

  check_result(retvals)
}

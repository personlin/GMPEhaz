#' Chiou and Youngs (2014), Taiwan E04
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The suffix identifies a Taiwan coefficient set. The cited paper
#'   describes the parent model.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param Ztor Depth to the top of the rupture (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon.
#' @param Vs30_class Use 1 for a measured Vs30 and 0 for an estimated value.
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#' @param Rx Signed horizontal distance perpendicular to the top edge of the rupture
#'   (km).
#' @param regionflag 0 Global, 1 Japan and Italy, 2 Wenchuan (note only for M7.9).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Rjb}, \code{specT},
#'   \code{period}, \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{dip},
#'   \code{Ztor}, \code{ftype}, \code{Z1.0}, \code{vs30_class}, \code{hwflag},
#'   \code{Rx}, \code{regionflag}, \code{phi}, \code{tau}.
#'
#' @references
#' Chiou, B. S.-J., and R. R. Youngs (2014), Update of the Chiou and Youngs NGA
#'   model for the average horizontal component of peak ground motion and response
#'   spectra, Earthquake Spectra, 30(3), 1117-1153. \doi{10.1193/072813EQS219M}
#'
#' @seealso \code{\link{CY14}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' CY14.tw.E04(Mag = 6, Rrup = 20, Rjb = 20, Prd = 0, Vs30 = 760, Dip = 90,
#'             Ztor = 0, ftype = 0, Z1.0 = 0.5, Vs30_class = 1, hwflag = 0,
#'             Rx = 20, regionflag = 0)
#'
#' @export
CY14.tw.E04 <- function(Mag, Rrup, Rjb, Prd, Vs30, Dip, Ztor, ftype=0, Z1.0, Vs30_class=1, hwflag=0, Rx,
                    regionflag=0){
  check_inputs("CY14.tw.E04", environment())
  retvals <- .Fortran("S04_CY14_TW_E04", mag=as.single(Mag), Rrup=as.single(Rrup), Rbjf=as.single(Rjb),
                      specT=as.single(Prd), period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      iflag=as.integer(0), vs=as.single(Vs30), Delta=as.single(Dip), DTor=as.single(Ztor),
                      ftype=as.single(ftype), depthvs10=as.single(Z1.0), vs30_class=as.integer(Vs30_class),
                      hwflag=as.integer(hwflag), Rx=as.single(Rx), regionflag=as.integer(regionflag),
                      phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "Rrup", "Rjb", "specT", "period", "lnY", "sigma", "iflag", "Vs30",
                      "dip", "Ztor", "ftype", "Z1.0", "vs30_class", "hwflag", "Rx", "regionflag",
                      "phi", "tau")
  check_result(retvals)
}

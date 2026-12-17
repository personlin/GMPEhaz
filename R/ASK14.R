#' Abrahamson, Silva and Kamai (2014)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration. The special code -1 selects PGV.
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param rupwidth Down-dip rupture width (km).
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#' @param Ztor Depth to the top of the rupture (km).
#' @param Vs30_class Use 1 for a measured Vs30 and 0 for an estimated value.
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon.
#' @param Rx Signed horizontal distance perpendicular to the top edge of the rupture
#'   (km).
#' @param Ry0 Horizontal distance beyond the end of the rupture, parallel to strike
#'   (km).
#' @param regionflag Regional attenuation flag, 0 = Global, 1 = Taiwan, 2 = China, 3
#'   = Japan.
#' @param msasflag Legacy flag (0 or 1). The HAZ routine fixes CRjb at 999.9 km,
#'   so the aftershock correction is zero for both settings.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. Negative codes return
#'   native values. Do not apply the acceleration conversion to them. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{dip}, \code{ftype}, \code{rupwidth},
#'   \code{Rrup}, \code{Rjb}, \code{Vs30}, \code{hwflag}, \code{lnY}, \code{sigma},
#'   \code{specT}, \code{period}, \code{Ztor}, \code{iflag}, \code{vs30_class},
#'   \code{Z1.0}, \code{Rx}, \code{Ry0}, \code{regionflag}, \code{msasflag},
#'   \code{phi}, \code{tau}.
#'
#' @references
#' Abrahamson, N. A., W. J. Silva, and R. Kamai (2014), Summary of the ASK14 ground
#'   motion relation for active crustal regions, Earthquake Spectra, 30(3),
#'   1025-1055. \doi{10.1193/070913EQS198M}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' ASK14(Mag = 6, Rrup = 20, Rjb = 20, Prd = 0, Dip = 90, ftype = 0,
#'       rupwidth = 10, Vs30 = 760, hwflag = 0, Ztor = 0, Vs30_class = 1,
#'       Z1.0 = 0.5, Rx = 20, Ry0 = 10, regionflag = 0, msasflag = 0)
#'
#' @export
ASK14 <- function(Mag, Rrup, Rjb, Prd, Dip, ftype=0, rupwidth, Vs30=760, hwflag=0,
                     Ztor, Vs30_class=1, Z1.0, Rx, Ry0, regionflag=0, msasflag=0){
  check_inputs("ASK14", environment())
  retvals <- .Fortran("ASK_NGAWest2_2013", mag=as.single(Mag), dip=as.single(Dip), ftype=as.single(ftype),
                      fltWidth=as.single(rupwidth), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      vs30=as.single(Vs30),hwflag=as.integer(hwflag), lnY=as.single(0.1), sigma=as.single(0),
                      specT=as.single(Prd),period2=as.single(0), ztor=as.single(Ztor), iflag=as.integer(0),
                      vs30_class=as.integer(Vs30_class),z10=as.single(Z1.0), Rx=as.single(Rx), Ry0=as.single(Ry0),
                      regionflag=as.integer(regionflag),msasflag=as.integer(msasflag),
                      phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "dip", "ftype", "rupwidth", "Rrup", "Rjb", "Vs30", "hwflag", "lnY", "sigma",
                      "specT", "period", "Ztor", "iflag", "vs30_class", "Z1.0", "Rx", "Ry0", "regionflag",
                      "msasflag","phi", "tau")
  check_result(retvals)
}

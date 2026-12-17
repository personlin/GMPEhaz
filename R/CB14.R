#' Campbell and Bozorgnia (2014)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration. The special code -1 selects PGV.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Ztor Depth to the top of the rupture (km).
#' @param Z2.5 Depth (km) to the 2.5 km/s shear-wave velocity horizon.
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param depth Hypocentral depth below the surface (km).
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#' @param Rx Signed horizontal distance perpendicular to the top edge of the rupture
#'   (km).
#' @param rupwidth Down-dip rupture width (km).
#' @param regionflag Regional attenuation flag, 0 = California, 1 = Japan 2 = China,
#'   3 = Italy.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. Negative codes return
#'   native values. Do not apply the acceleration conversion to them. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Rjb}, \code{ftype},
#'   \code{specT}, \code{period}, \code{lnY}, \code{sigma}, \code{iflag},
#'   \code{Vs30}, \code{Ztor}, \code{Z2.5}, \code{dip}, \code{depth}, \code{hwflag},
#'   \code{Rx}, \code{rupwidth}, \code{regionflag}, \code{phi}, \code{tau}.
#'
#' @references
#' Campbell, K. W., and Y. Bozorgnia (2014), NGA-West2 ground motion model for the
#'   average horizontal components of PGA, PGV, and 5\% damped linear acceleration
#'   response spectra, Earthquake Spectra, 30(3), 1087-1115.
#'   \doi{10.1193/062913EQS175M}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' CB14(Mag = 6, Rrup = 20, Rjb = 20, ftype = 0, Prd = 0, Vs30 = 760,
#'      Ztor = 0, Z2.5 = 1.5, Dip = 90, depth = 10, hwflag = 0, Rx = 20,
#'      rupwidth = 10, regionflag = 0)
#'
#' @export
CB14 <- function(Mag, Rrup, Rjb, ftype=0, Prd, Vs30=760,
                    Ztor, Z2.5, Dip, depth, hwflag=0, Rx, rupwidth, regionflag=0){
  check_inputs("CB14", environment())
  retvals <- .Fortran("CB_NGAWest2_2013", mag=as.single(Mag), Rrup=as.single(Rrup), Rbjf=as.single(Rjb),
                      ftype=as.single(ftype), specT=as.single(Prd), period2=as.single(0),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                      vs=as.single(Vs30), depthtop=as.single(Ztor), D25=as.single(Z2.5), Dip=as.single(Dip),
                      depth=as.single(depth), hwflag=as.integer(hwflag), Rx=as.single(Rx),
                      rupwidth=as.single(rupwidth), regionflag=as.integer(regionflag),
                      phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "Rrup", "Rjb", "ftype", "specT", "period", "lnY", "sigma", "iflag", "Vs30",
                      "Ztor", "Z2.5", "dip", "depth", "hwflag", "Rx", "rupwidth", "regionflag", "phi", "tau")
  check_result(retvals)
}

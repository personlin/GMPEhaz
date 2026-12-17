#' Abrahamson, Gregor and Addo (2016), Taiwan C01
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. The suffix identifies a Taiwan coefficient
#'   set. The cited paper describes the parent model.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Ztor Depth to the top of the rupture (km).
#' @param depth Hypocentral depth below the surface (km).
#' @param Rhypo Hypocentral distance (km). Used for intraslab events.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{ftype}, \code{Rrup}, \code{Vs30},
#'   \code{lnY}, \code{sigma}, \code{specT}, \code{period}, \code{iflag},
#'   \code{Ztor}, \code{depth}, \code{Rhypo}.
#'
#' @references
#' Norman Abrahamson, Nicholas Gregor, and Kofi Addo (2016) BC Hydro Ground Motion
#'   Prediction Equations for Subduction Earthquakes, Earthquake Spectra, Vol. 32,
#'   No. 1, pp. 23-44. \doi{10.1193/051712EQS188MR}
#'
#' @seealso \code{\link{BCHydroSubV3}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' AGA16.tw.C01(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Vs30 = 760, Ztor = 3,
#'              depth = 10, Rhypo = 20)
#'
#' @export
AGA16.tw.C01 <- function(Mag, Rrup, Prd, ftype=0, Vs30, Ztor, depth, Rhypo) {
  check_inputs("AGA16.tw.C01", environment())
  retvals <- .Fortran("S04_AGA16_TW_C01", mag=as.single(Mag), fType=as.single(ftype), rRup=as.single(Rrup),
                      vs30=as.single(Vs30), lnSa=as.single(0.1), sigma1=as.single(0),
                      specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                      Ztor=as.single(Ztor), depth=as.single(depth), disthypo=as.single(Rhypo))
  names(retvals) <- c("mag", "ftype", "Rrup", "Vs30", "lnY", "sigma", "specT",  "period", "iflag",
                      "Ztor", "depth", "Rhypo")
  check_result(retvals)
}

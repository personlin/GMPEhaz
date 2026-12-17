#' BC Hydro version 3
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. For interface events, deltaC1 interpolates
#'   in log period between 0.3 and 3 s. The slab branch uses -0.3.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.02 to 10 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param forearc Site position relative to the volcanic arc (0 forearc, 1 backarc).
#' @param depth Hypocentral depth below the surface (km).
#' @param Rhypo Hypocentral distance (km). Used for intraslab events.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{ftype}, \code{Rrup}, \code{Vs30},
#'   \code{lnY}, \code{sigma}, \code{specT}, \code{period}, \code{iflag},
#'   \code{forearc}, \code{depth}, \code{Rhypo}, \code{deltac1}.
#'
#' @references
#' Norman Abrahamson, Nicholas Gregor, and Kofi Addo (2016) BC Hydro Ground Motion
#'   Prediction Equations for Subduction Earthquakes, Earthquake Spectra, Vol. 32,
#'   No. 1, pp. 23-44. \doi{10.1193/051712EQS188MR}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' BCHydroSubV3(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Vs30 = 760,
#'              forearc = 1, depth = 10, Rhypo = 20)
#'
#' @export
BCHydroSubV3 <- function(Mag, Rrup, Prd, ftype=0, Vs30, forearc=1, depth, Rhypo) {
  check_inputs("BCHydroSubV3", environment())
  if (ftype == 0) {
    if (Prd <= 0.3) {
      deltaC1 = 0.2
    }else if (Prd > 0.3 & Prd <= 0.5) {
      deltaC1 = 0.2 + (0.1-0.2)*(log(Prd)-log(0.3)) / (log(0.5)-log(0.3))
    }else if (Prd > 0.5 & Prd <= 1.0) {
      deltaC1 = 0.1 + (0.0-0.1)*(log(Prd)-log(0.5)) / (log(1.0)-log(0.5))
    }else if (Prd > 1.0 & Prd <= 2.0){
      deltaC1 = 0.0 + (-0.1-0.0)*(log(Prd)-log(1.0)) / (log(2.0)-log(1.0))
    }else if (Prd > 2.0 & Prd <= 3.0){
      deltaC1 = -0.1 + (-0.2+0.1)*(log(Prd)-log(2.0)) / (log(3.0)-log(2.0))
    }else{
      deltaC1 = -0.2
    }
  }else{
    deltaC1 = -0.3
  }
  retvals <- .Fortran("BCHydroSub_V3", mag=as.single(Mag), ftype=as.single(ftype), rRup=as.single(Rrup),
                      vs30=as.single(Vs30), lnSa=as.single(0.1), sigma=as.single(0),
                      specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                      forearc=as.integer(forearc), depth=as.single(depth), disthypo=as.single(Rhypo),
                      deltac1=as.single(deltaC1))
  names(retvals) <- c("mag", "ftype", "Rrup", "Vs30", "lnY", "sigma", "specT",  "period", "iflag",
                      "forearc", "depth", "Rhypo", "deltac1")
  check_result(retvals)
}

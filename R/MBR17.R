#' Montalva et al. (2017)
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario.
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
#'   \code{forearc}, \code{depth}, \code{Rhypo}.
#'
#' @references
#' Montalva, G. A., Bastias, N., and Rodriguez-Marek, A. (2017). Ground-Motion
#'   Prediction Equation for the Chilean Subduction Zone. Bulletin of the
#'   Seismological Society of America, 107(2), 901-911. \doi{10.1785/0120160221}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' MBR17(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Vs30 = 760, forearc = 1,
#'       depth = 10, Rhypo = 20)
#'
#' @export
MBR17 <- function(Mag, Rrup, Prd, ftype=0, Vs30, forearc=1, depth, Rhypo) {
  check_inputs("MBR17", environment())
  retvals <- .Fortran("Montalva2017", mag=as.single(Mag), ftype=as.single(ftype), rRup=as.single(Rrup),
                      vs30=as.single(Vs30), lnY=as.single(0.1), sigma=as.single(0),
                      specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                      forearc=as.integer(forearc), depth=as.single(depth), disthypo=as.single(Rhypo))
  names(retvals) <- c("mag", "ftype", "Rrup", "Vs30", "lnY", "sigma", "specT",  "period", "iflag",
                      "forearc", "depth", "Rhypo")
  check_result(retvals)
}

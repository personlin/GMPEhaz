#' Zhao et al. (2016), crust and upper mantle
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param sclass Site class code (0 hard rock, 1 SC I, 2 SC II, 3 SC III, 4 SC IV).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param sourceclass 0 for crustal or 3 for upper mantle.
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{ftype}, \code{lnY},
#'   \code{sigma}, \code{sclass}, \code{specT}, \code{period}, \code{iflag},
#'   \code{sourcetype}, \code{depth}, \code{phi}, \code{tau}.
#'
#' @references
#' Zhao, J. et al. (2016), Ground-Motion Prediction Equations for Shallow Crustal
#'   and Upper-Mantle Earthquakes in Japan Using Site Class and Simple Geometric
#'   Attenuation Functions, Bulletin of the Seismological Society of America,
#'   106(4), 1552-1569. \doi{10.1785/0120150063}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Zh16Cru(Mag = 6, Rrup = 20, ftype = 0, sclass = 1, Prd = 0,
#'         sourceclass = 0, depth = 10)
#'
#' @export
Zh16Cru <- function(Mag, Rrup, ftype=0, sclass=1.0, Prd=0, sourceclass=0.0, depth=10){
  check_inputs("Zh16Cru", environment())
  sourceclass <- 0   # set for crustal model
  retvals <- .Fortran("r_zhaoetal2016_cru", m=as.single(Mag), dist=as.single(Rrup), ftype=as.single(ftype),
                      lnY=as.single(0.1), sigma=as.single(0), sclass=as.single(sclass),
                      specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                      sourcetype=as.single(sourceclass), depth=as.single(depth),
                      phiT=as.single(0.0), tauT=as.single(0.0))
  names(retvals) <- c("mag", "Rrup", "ftype", "lnY", "sigma", "sclass", "specT", "period", "iflag",
                      "sourcetype", "depth", "phi", "tau")
  check_result(retvals)
}

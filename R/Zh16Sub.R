#' Zhao et al. (2016), subduction selector
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. Choose the interface or slab equation with
#'   \code{sourceclass}.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param sclass Site class code (0 hard rock, 1 SC I, 2 SC II, 3 SC III, 4 SC IV).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param sourceclass 1 for interface or 2 for slab.
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{sclass}, \code{specT}, \code{period}, \code{iflag}, \code{sourcetype},
#'   \code{depth}, \code{phi}, \code{tau}.
#'
#' @references
#' Zhao, J. et al. (2016), Ground-Motion Prediction Equations for Subduction
#'   Interface Earthquakes in Japan Using Site Class and Simple Geometric
#'   Attenuation Functions, Bulletin of the Seismological Society of America,
#'   106(4), 1518-1534. \doi{10.1785/0120150034}
#'
#' Zhao, J. et al. (2016),
#'   Ground-Motion Prediction Equations for Subduction Slab Earthquakes in Japan
#'   Using Site Class and Simple Geometric Attenuation Functions, Bulletin of the
#'   Seismological Society of America, 106(4), 1535-1551. \doi{10.1785/0120150056}
#'
#' @seealso \code{\link{Zh16Inter}}, \code{\link{Zh16Slab}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Zh16Sub(Mag = 6, Rrup = 20, sclass = 1, Prd = 0, sourceclass = 1,
#'         depth = 10)
#'
#' @export
Zh16Sub <- function(Mag, Rrup, sclass=1.0, Prd=0, sourceclass=1.0, depth=10){
  check_inputs("Zh16Sub", environment())
  if (sourceclass < 1.5){
    retvals <- .Fortran("r_zhaoetal2016_int", m=as.single(Mag), dist=as.single(Rrup), ftype=as.single(0.0),
                        lnY=as.single(0.1), sigma=as.single(0), sclass=as.single(sclass),
                        specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                        sourcetype=as.single(sourceclass), depth=as.single(depth),
                        phiT=as.single(0.0), tauT=as.single(0.0))
  } else {
    retvals <- .Fortran("r_zhaoetal2016_slab", m=as.single(Mag), dist=as.single(Rrup), ftype=as.single(0.0),
                        lnY=as.single(0.1), sigma=as.single(0), sclass=as.single(sclass),
                        specT=as.single(Prd), period1=as.single(0), iflag=as.integer(0),
                        sourcetype=as.single(sourceclass), depth=as.single(depth),
                        phiT=as.single(0.0), tauT=as.single(0.0))
  }
  names(retvals) <- c("mag", "Rrup", "ftype", "lnY", "sigma", "sclass", "specT", "period", "iflag",
                      "sourcetype", "depth", "phi", "tau")
  retvals$ftype <- NULL
  check_result(retvals)
}

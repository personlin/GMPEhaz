#' McVerry et al. (2006)
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 3 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Ztor Depth to the top of the rupture (km).
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param rupwidth Down-dip rupture width (km).
#' @param depth Hypocentral depth below the surface (km).
#' @param Sc Site class C indicator (0 or 1).
#' @param Sd Site class D indicator (0 or 1).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{ftype}, \code{Ztor}, \code{dip},
#'   \code{rupwidth}, \code{depth}, \code{Sc}, \code{Sd}.
#'
#' @references
#' McVerry, G. H., Zhao, J. X., Abrahamson, N. A., and Somerville, P. G. (2006). New
#'   Zealand acceleration response spectrum attenuation relations for crustal and
#'   subduction zone earthquakes, Bulletin of the New Zealand Society for Earthquake
#'   Engineering, 39(1), 1-58. \doi{10.5459/bnzsee.39.1.1-58}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Mcverry2006Sub(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Ztor = 0, Dip = 90,
#'                rupwidth = 10, depth = 10, Sc = 0, Sd = 0)
#'
#' @export
Mcverry2006Sub <- function(Mag, Rrup, Prd, ftype=0, Ztor, Dip, rupwidth, depth, Sc=0, Sd=0){
  check_inputs("Mcverry2006Sub", environment())
  retvals <- .Fortran("S02_McVerry_Subduction_2006", m=as.single(Mag), Rrup=as.single(Rrup),
                        specT=as.single(Prd), period2=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                        iflag=as.integer(0), Ftype=as.single(ftype), depthtop=as.single(Ztor), dip=as.single(Dip),
                        width=as.single(rupwidth), hypodepth=as.single(depth), Sc=as.single(Sc), Sd=as.single(Sd))
  names(retvals) <- c("mag", "Rrup",  "specT", "period", "lnY", "sigma", "iflag", "ftype", "Ztor", "dip",
                      "rupwidth", "depth", "Sc", "Sd")
  check_result(retvals)
}

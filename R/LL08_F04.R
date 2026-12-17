#' Lin and Lee (2008), Taiwan F04
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. The suffix identifies a Taiwan coefficient
#'   set. The cited paper describes the parent model.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Ztor Depth to the top of the rupture (km).
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{Ztor}, \code{ftype}, \code{Vs30}.
#'
#' @references
#' Lin, P.-S., and C.-T. Lee (2008), Ground-motion attenuation relationships for
#'   subduction-zone earthquakes in northeastern Taiwan, Bulletin of the
#'   Seismological Society of America, 98(1), 220-240. \doi{10.1785/0120060002}
#'
#' @seealso \code{\link{LL08}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' LL08.F04(Mag = 6, Rrup = 20, Ztor = 10, ftype = 0, Prd = 0, Vs30 = 760)
#'
#' @export
LL08.F04 <- function(Mag, Rrup, Ztor, ftype=0, Prd, Vs30=760) {
  check_inputs("LL08.F04", environment())
  retvals <- .Fortran("S04_LL08_F04", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                        Ztor=as.single(Ztor), ftype=as.single(ftype), vs30=as.single(Vs30))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "Ztor", "ftype", "Vs30")
  check_result(retvals)
}

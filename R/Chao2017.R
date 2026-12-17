#' Chao et al. (2017), Taiwan
#'
#' Estimate ground motion and log standard deviation for one crustal, interface
#'   or intraslab earthquake scenario. The year identifies the bundled
#'   implementation. The related 2020 publication may use different coefficients.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration. The special code -2 selects PGAraw,max.
#' @param ftype For crustal events use -1 normal, 0 strike-slip or 1 reverse. For
#'   subduction use 0 interface or 1 intraslab.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param Vs30_class Use 1 for a measured Vs30 and 0 for an estimated value.
#' @param Ztor Depth to the top of the rupture (km).
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon. Must be
#'   positive.
#' @param sourcetype Source setting (0 crustal, 1 subduction).
#' @param msasflag Use 0 for a mainshock and 1 for an aftershock.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. Negative codes return
#'   native values. Do not apply the acceleration conversion to them. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{ftype}, \code{lnY},
#'   \code{sigma}, \code{specT}, \code{Vs30}, \code{Ztor}, \code{Z10},
#'   \code{Vs30_class}, \code{period}, \code{iflag}, \code{sourcetype}, \code{phi},
#'   \code{tau}, \code{msasflag}.
#'
#' @references
#' Chao, S.-H., Chiou, B., Hsu, C.-C., and Lin, P.-S. (2020). A horizontal
#'   ground-motion model for crustal and subduction earthquakes in Taiwan.
#'   Earthquake Spectra. \doi{10.1177/8755293019891711}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Chao2017(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, Vs30 = 760,
#'          Vs30_class = 0, Ztor = 0, Z1.0 = 0.05, sourcetype = 0)
#'
#' @export
Chao2017 <- function(Mag, Rrup, Prd=0, ftype=0, Vs30=760, Vs30_class=0, Ztor = 0, Z1.0=0.0058959, sourcetype=0,
                     msasflag = 0){
  check_inputs("Chao2017", environment())
  retvals <- .Fortran("r_s04_chao2017", mag=as.single(Mag), dist=as.single(Rrup), ftype=as.single(ftype),
                      lnY=as.single(0.1), sigma=as.single(0), specT=as.single(Prd), vs=as.single(Vs30),
                      Ztor=as.single(Ztor), Z10=as.single(Z1.0), vs30_class=as.integer(Vs30_class),
                      period1=as.single(0), iflag=as.integer(0),
                      sourcetype=as.single(sourcetype),
                      phi=as.single(0.0), tau=as.single(0.0), msasflag=as.integer(msasflag))
  names(retvals) <- c("mag", "Rrup", "ftype", "lnY", "sigma", "specT", "Vs30", "Ztor", "Z10", "Vs30_class",
                      "period", "iflag", "sourcetype", "phi", "tau", "msasflag")
  check_result(retvals)
}

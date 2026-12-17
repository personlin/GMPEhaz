#' Campbell and Bozorgnia (2003), horizontal
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. Select at most one site indicator and one fault indicator. Pass zeros
#'   for the reference categories.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Rseis Distance to the seismogenic part of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.05 to 4 seconds for spectral
#'   acceleration.
#' @param Svfs Very firm soil indicator (0 or 1).
#' @param Ssr Soft rock indicator (0 or 1).
#' @param Sfr Firm rock indicator (0 or 1).
#' @param Frv Reverse fault indicator (0 or 1).
#' @param Fth Thrust fault indicator (0 or 1).
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rseis}, \code{Rjb}, \code{lnY},
#'   \code{sigma}, \code{specT}, \code{period}, \code{Svfs}, \code{Ssr}, \code{Sfr},
#'   \code{Frv}, \code{Fth}, \code{hwflag}, \code{iflag}.
#'
#' @references
#' Campbell, Kenneth W. and Bozorgnia, Yousef (2003), Updated Near-Source
#'   Ground-Motion (Attenuation) Relations for the Horizontal and Vertical
#'   Components of Peak Ground Acceleration and Acceleration Response Spectra,
#'   Bulletin of the Seismological Society of America, 93(1), 314-331.
#'   \doi{10.1785/0120020029}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Camp03H(Mag = 6, Rjb = 20, Rseis = 20, Prd = 0, Svfs = 0, Ssr = 0, Sfr = 0,
#'         Frv = 0, Fth = 0)
#'
#' @export
Camp03H <- function(Mag, Rjb, Rseis, Prd, Svfs, Ssr, Sfr, Frv, Fth, hwflag=0) {
  check_inputs("Camp03H", environment())
  retvals <- .Fortran("Camp03_H", mag=as.single(Mag), seismodist=as.single(Rseis), jbDist=as.single(Rjb),
                      lnY=as.single(0.1), sigma=as.single(0), specT=as.single(Prd), period1=as.single(0),
                      Svfs=as.single(Svfs), Ssr=as.single(Ssr), Sfr=as.single(Sfr),
                      Frv=as.single(Frv), Fth=as.single(Fth), hwflag=as.integer(hwflag),
                      iflag=as.integer(0))
  names(retvals) <- c("mag", "Rseis", "Rjb", "lnY", "sigma", "specT", "period", "Svfs", "Ssr", "Sfr",
                      "Frv", "Fth", "hwflag", "iflag")
  check_result(retvals)
}

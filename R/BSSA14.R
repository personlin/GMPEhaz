#' Boore et al. (2014)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration. The special code -1 selects PGV.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Z1.0 Depth (km) to the 1.0 km/s shear-wave velocity horizon.
#' @param regionflag Regional attenuation flag, 0 = Global, 1 = China-Turkey, 2 =
#'   Italy-Japan.
#' @param basinflag Basin adjustment switch (0 off, 1 on) for routines that
#'   implement the term.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. Negative codes return
#'   native values. Do not apply the acceleration conversion to them. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rjb}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{Vs30}, \code{ftype},
#'   \code{pga4nl}, \code{Z1.0}, \code{regionflag}, \code{basinflag}, \code{phi},
#'   \code{tau}.
#'
#' @references
#' Boore, D. M., J. P. Stewart, E. Seyhan, and G. M. Atkinson (2014), NGA-West2
#'   equations for predicting PGA, PGV, and 5\% damped PSA for shallow crustal
#'   earthquakes, Earthquake Spectra, 30(3), 1057-1085. \doi{10.1193/070113EQS184M}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' BSSA14(Mag = 6, Rjb = 20, Prd = 0, Vs30 = 760, ftype = 0, Z1.0 = 0.5,
#'        regionflag = 0, basinflag = 0)
#'
#' @export
BSSA14 <- function(Mag, Rjb, Prd, Vs30, ftype=0, Z1.0, regionflag=0, basinflag=0){
  check_inputs("BSSA14", environment())
  retvals <- .Fortran("BSSA_NGAWest2_2013", mag=as.single(Mag), Rbjf=as.single(Rjb),
                      specT=as.single(Prd), period2=as.single(0), lnY=as.single(0.1),
                      sigma=as.single(0), iflag=as.integer(0), vs=as.single(Vs30),
                      ftype=as.single(ftype), pga4nl=as.single(0.0), z10=as.single(Z1.0),
                      regionflag=as.integer(regionflag), basinflag=as.integer(basinflag),
                      phi=as.single(0.0), tau=as.single(0.0))
  names(retvals) <- c("mag", "Rjb", "specT", "period", "lnY", "sigma", "iflag", "Vs30",
                      "ftype", "pga4nl", "Z1.0", "regionflag", "basinflag", "phi", "tau")
  check_result(retvals)
}

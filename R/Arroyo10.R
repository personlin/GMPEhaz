#' Arroyo et al. (2010)
#'
#' Estimate ground motion and log standard deviation for one subduction interface
#'   earthquake scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.04 to 5 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{phi} and
#'   \code{tau} are the within-event and between-event terms. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{specT},
#'   \code{iflag}, \code{period}, \code{phi}, \code{tau}, \code{sigma}.
#'
#' @references
#' Arroyo, D., Garcia, D., Ordaz, M., Mora, M. A., and Singh, S. K. (2010). Strong
#'   ground-motion relations for Mexican interplate earthquakes. Journal of
#'   Seismology, 14, 769-785. \doi{10.1007/s10950-010-9200-0}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Arroyo2010(Mag = 6, Rrup = 20, Prd = 0)
#'
#' @export
Arroyo2010 <- function(Mag, Rrup, Prd) {
  check_inputs("Arroyo2010", environment())
  retvals <- .Fortran("Arroyo2010", mag=as.single(Mag), rRup=as.single(Rrup), lnSa=as.single(0.1),
                      specT=as.single(Prd), iflag=as.integer(0), period1=as.single(0),
                      phi1=as.single(0.1), tau1=as.single(0.1), sigma=as.single(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "specT", "iflag", "period", "phi", "tau","sigma")
  check_result(retvals)
}

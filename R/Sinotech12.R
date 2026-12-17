#' Sinotech (2012)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#' @param ftype Faulting code. Use -1 for normal, 0 for strike-slip or 1 for
#'   reverse. The routine groups -0.5 with strike-slip and 0.5 with reverse.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{Vs30}, \code{iflag}, \code{ftype}.
#'
#' @references
#' TG09221 (2012), \emph{TNGA ATTEN}. Report identifier and short title
#'   from \code{TG09221_2012} in \code{src/GMPEhaz.f}. The source does not
#'   supply a full bibliographic record.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Sinotech12(Mag = 6, Rrup = 20, Prd = 0, Vs30 = 760, ftype = 0)
#'
#' @export
Sinotech12 <- function(Mag, Rrup, Prd, Vs30=760, ftype){
  check_inputs("Sinotech12", environment())
  retvals <- .Fortran("TG09221_2012", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period1=as.single(0), lnY=as.single(0.1), sigma=as.single(0),
                      vs=as.single(Vs30), iflag=as.integer(0), ftype=as.single(ftype))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "Vs30", "iflag", "ftype")
  check_result(retvals)
}

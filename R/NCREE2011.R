#' NCREE (2011)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. At zero period this routine uses the 0.01 s coefficients as a PGA
#'   proxy.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 10 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation.
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}.
#'
#' @references
#' National Center for Research on Earthquake Engineering (NCREE) (2011). Research
#'   on area source and attenuation law parameters and nuclear power plant site
#'   response measurement. Commissioned research report by the Atomic Energy
#'   Council, Institute of Nuclear Energy Research, Taiwan.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' NCREE2011(Mag = 6, Rrup = 20, Prd = 0)
#'
#' @export
NCREE2011 <- function(Mag, Rrup, Prd){
  check_inputs("NCREE2011", environment())
  retvals <- .Fortran("NCREE_2011", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period1=as.single(0), lnY=as.single(0.1), sigma=as.single(0))
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma")
  check_result(retvals)
}

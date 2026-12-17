#' Loh (1996), PGA only
#'
#' Estimate peak ground acceleration for one crustal earthquake scenario.
#'
#' @param Mag Local magnitude (ML).
#' @param Rrup Shortest distance to the rupture surface (km).
#'
#' @return A named list containing \code{mag}, \code{Rrup}, \code{lnY},
#'   \code{sigma} and \code{period} (always zero). \code{lnY} is the natural
#'   log of PGA in gal. The log standard deviation \code{sigma} is 0.617.
#' @details The equation first computes the natural log of PGA in g.
#'   The routine adds 6.89 for the return value. Use \code{exp(lnY - 6.89)}
#'   for PGA in g. The example evaluates the equation independently in R.
#'
#' @references
#' The bundled \code{src/GMPEhaz.f} identifies this as Loh (1996). The source does
#'   not supply a full bibliographic record.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Mag <- 6
#' Rrup <- 20
#' pga <- Loh96(Mag, Rrup)
#' log_g <- -3.601 + 1.1158 * Mag -
#'   1.6471 * log(Rrup + 0.141 * exp(0.656 * Mag))
#' c(HAZ = exp(pga$lnY - 6.89), direct = exp(log_g))
#'
#' @export
Loh96 <- function(Mag, Rrup) {
  check_inputs("Loh96", environment())
  retvals <- .Fortran("r_loh96", mag=as.single(Mag), rupDist=as.single(Rrup),
                      lnY=as.single(0.1), sigma=as.single(0), period=as.single(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "period")
  check_result(retvals)
}

#' Youngs et al. (1997), rock
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. This function uses the rock coefficients
#'   directly.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.075 to 3 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{period}, \code{specT}, \code{ftype}, \code{depth}, \code{iflag}.
#'
#' @references
#' Youngs, R. R., S.-J. Chiou, W. J. Silva, and J. R. Humphrey (1997), Strong ground
#'   motion attenuation relationships for subduction zone earthquakes, Seismological
#'   Research Letters, 68(1), 58-73. \doi{10.1785/gssrl.68.1.58}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Youngs97Rock(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, depth = 10)
#'
#' @export
Youngs97Rock <- function(Mag, Rrup, Prd, ftype=0, depth) {
  check_inputs("Youngs97Rock", environment())
  retvals <- .Fortran("r_youngs97_rock", mag=as.single(Mag), rupdist=as.single(Rrup), lnY=as.single(0.1),
                      sigma=as.single(0), period=as.single(0), specT=as.single(Prd),ftype=as.single(ftype),
                      depth=as.single(depth), iflag=as.integer(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "period", "specT", "ftype", "depth", "iflag")
  check_result(retvals)
}

#' Youngs et al. (1997), soil
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. This function uses the soil coefficients
#'   directly.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.075 to 4 seconds for spectral
#'   acceleration.
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param depth Hypocentral depth below the surface (km).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{lnY}, \code{sigma},
#'   \code{period}, \code{specT}, \code{ftype}, \code{depth}, \code{iflag}.
#'
#' @references
#' Youngs, R. R., S.-J. Chiou, W. J. Silva, and J. R. Humphrey (1997), Strong ground
#'   motion attenuation relationships for subduction zone earthquakes, Seismological
#'   Research Letters, 68(1), 58-73. \doi{10.1785/gssrl.68.1.58}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Youngs97Soil(Mag = 6, Rrup = 20, Prd = 0, ftype = 0, depth = 10)
#'
#' @export
Youngs97Soil <- function(Mag, Rrup, Prd, ftype=0, depth) {
  check_inputs("Youngs97Soil", environment())
  retvals <- .Fortran("r_youngs97_soil", mag=as.single(Mag), rupdist=as.single(Rrup), lnY=as.single(0.1),
                      sigma=as.single(0), period=as.single(0), specT=as.single(Prd),ftype=as.single(ftype),
                      depth=as.single(depth), iflag=as.integer(0))
  names(retvals) <- c("mag", "Rrup", "lnY", "sigma", "period", "specT", "ftype", "depth", "iflag")
  check_result(retvals)
}

#' Lin and Lee (2008)
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. The wrapper selects rock above 360 m/s and
#'   soil at or below 360 m/s. The historical R argument Rrup passes the distance
#'   unchanged. Use hypocentral distance to reproduce equation 10 of Lin and Lee
#'   (2008).
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Distance term (km). See the note on hypocentral distance above.
#' @param depth Hypocentral depth below the surface (km).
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
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{depth}, \code{ftype}.
#'
#' @references
#' Lin, P.-S., and C.-T. Lee (2008), Ground-motion attenuation relationships for
#'   subduction-zone earthquakes in northeastern Taiwan, Bulletin of the
#'   Seismological Society of America, 98(1), 220-240. \doi{10.1785/0120060002}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' LL08(Mag = 6, Rrup = 20, depth = 10, ftype = 0, Prd = 0, Vs30 = 760)
#'
#' @export
LL08 <- function(Mag, Rrup, depth, ftype, Prd, Vs30=760) {
  check_inputs("LL08", environment())
  if (Vs30 > 360){
    retvals <- .Fortran("LinLee08rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                        depth=as.single(depth), ftype=as.single(ftype)
    )
  } else {
    retvals <- .Fortran("LinLee08soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                        depth=as.single(depth), ftype=as.single(ftype)
    )
  }
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "depth", "ftype")
  check_result(retvals)
}

#' Lin and Lee (2008), rock
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. This function uses the rock coefficients
#'   directly. The historical R argument Rrup passes the distance unchanged. Use
#'   hypocentral distance to reproduce equation 10 of Lin and Lee (2008).
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Distance term (km). See the note on hypocentral distance above.
#' @param depth Hypocentral depth below the surface (km).
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{depth}, \code{ftype}.
#'
#' @references
#' Lin, P.-S., and C.-T. Lee (2008), Ground-motion attenuation relationships for
#'   subduction-zone earthquakes in northeastern Taiwan, Bulletin of the
#'   Seismological Society of America, 98(1), 220-240. \doi{10.1785/0120060002}
#'
#' @seealso \code{\link{LL08}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' LL08Rock(Mag = 6, Rrup = 20, depth = 10, ftype = 0, Prd = 0)
#'
#' @export
LL08Rock <- function(Mag, Rrup, depth, ftype, Prd) {
  check_inputs("LL08Rock", environment())
  retvals <- .Fortran("LinLee08rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                      depth=as.single(depth), ftype=as.single(ftype)
  )
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "depth", "ftype")
  check_result(retvals)
}

#' Lin and Lee (2008), soil
#'
#' Estimate ground motion and log standard deviation for one interface or
#'   intraslab earthquake scenario. This function uses the soil coefficients
#'   directly. The historical R argument Rrup passes the distance unchanged. Use
#'   hypocentral distance to reproduce equation 10 of Lin and Lee (2008).
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Distance term (km). See the note on hypocentral distance above.
#' @param depth Hypocentral depth below the surface (km).
#' @param ftype Event type (0 interface, 1 intraslab).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}, \code{depth}, \code{ftype}.
#'
#' @references
#' Lin, P.-S., and C.-T. Lee (2008), Ground-motion attenuation relationships for
#'   subduction-zone earthquakes in northeastern Taiwan, Bulletin of the
#'   Seismological Society of America, 98(1), 220-240. \doi{10.1785/0120060002}
#'
#' @seealso \code{\link{LL08}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' LL08Soil(Mag = 6, Rrup = 20, depth = 10, ftype = 0, Prd = 0)
#'
#' @export
LL08Soil <- function(Mag, Rrup, depth, ftype, Prd) {
  check_inputs("LL08Soil", environment())
  retvals <- .Fortran("LinLee08soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                      period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0),
                      depth=as.single(depth), ftype=as.single(ftype)
  )
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag", "depth", "ftype")
  check_result(retvals)
}

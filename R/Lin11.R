#' Lin et al. (2011)
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. The wrapper selects rock above 360 m/s and soil at or below 360 m/s.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#' @param Vs30 Time-averaged shear-wave velocity over the top 30 m (m/s).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Lin, P.-S., C.-T. Lee, C.-T. Cheng, and C.-H. Sung (2011), Response spectral
#'   attenuation relations for shallow crustal earthquakes in Taiwan, Engineering
#'   Geology, 121(3-4), 150-164. \doi{10.1016/j.enggeo.2011.04.019}
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Lin11(Mag = 6, Rrup = 20, Prd = 0, hwflag = 0, Vs30 = 760)
#'
#' @export
Lin11 <- function(Mag, Rrup, Prd, hwflag=0, Vs30=760){
  check_inputs("Lin11", environment())
  if(Vs30 >360){
    if(hwflag==0){
      retvals <- .Fortran("Lin_fw_rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                          period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
    }else{
      retvals <- .Fortran("Lin_hw_rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                          period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
    }
  }else{
    if(hwflag==0){
      retvals <- .Fortran("Lin_fw_soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                          period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
    }else{
      retvals <- .Fortran("Lin_hw_soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                          period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
    }
  }
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag")
  check_result(retvals)
}

#' Lin et al. (2011), rock
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. This function uses the rock coefficients directly.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Lin, P.-S., C.-T. Lee, C.-T. Cheng, and C.-H. Sung (2011), Response spectral
#'   attenuation relations for shallow crustal earthquakes in Taiwan, Engineering
#'   Geology, 121(3-4), 150-164. \doi{10.1016/j.enggeo.2011.04.019}
#'
#' @seealso \code{\link{Lin11}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Lin11Rock(Mag = 6, Rrup = 20, Prd = 0, hwflag = 0)
#'
#' @export
Lin11Rock <- function(Mag, Rrup, Prd, hwflag=0){
  check_inputs("Lin11Rock", environment())
  if(hwflag==0){
    retvals <- .Fortran("Lin_fw_rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
  }else{
    retvals <- .Fortran("Lin_hw_rock", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
  }
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag")
  check_result(retvals)
}

#' Lin et al. (2011), soil
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. This function uses the soil coefficients directly.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 5 seconds for spectral
#'   acceleration.
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{specT}, \code{period},
#'   \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Lin, P.-S., C.-T. Lee, C.-T. Cheng, and C.-H. Sung (2011), Response spectral
#'   attenuation relations for shallow crustal earthquakes in Taiwan, Engineering
#'   Geology, 121(3-4), 150-164. \doi{10.1016/j.enggeo.2011.04.019}
#'
#' @seealso \code{\link{Lin11}}, \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Lin11Soil(Mag = 6, Rrup = 20, Prd = 0, hwflag = 0)
#'
#' @export
Lin11Soil <- function(Mag, Rrup, Prd, hwflag=0){
  check_inputs("Lin11Soil", environment())
  if(hwflag==0){
    retvals <- .Fortran("Lin_fw_soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
  }else{
    retvals <- .Fortran("Lin_hw_soil", mag=as.single(Mag), rupdist=as.single(Rrup), specT=as.single(Prd),
                        period=as.single(0), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))
  }
  names(retvals) <- c("mag", "Rrup", "specT", "period", "lnY", "sigma", "iflag")
  check_result(retvals)
}

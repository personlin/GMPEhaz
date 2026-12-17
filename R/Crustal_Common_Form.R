#' Crustal common form 001
#'
#' Estimate ground motion and log standard deviation for one crustal earthquake
#'   scenario. Each numbered function evaluates a separate coefficient set with
#'   fixed sigma of 0.65. No logic-tree weights are applied. Positive coefficient
#'   periods are 0.01, 0.2 and 2 s.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Rjb Joyner-Boore distance to the surface projection of the rupture (km).
#' @param Ztor Depth to the top of the rupture (km).
#' @param ftype Faulting code (-1 normal, 0 strike-slip, 1 reverse). Oblique values
#'   -0.5 and 0.5 follow the native model conventions.
#' @param Dip Fault dip in degrees, greater than 0 and at most 90.
#' @param rupwidth Down-dip rupture width (km).
#' @param Rx Signed horizontal distance perpendicular to the top edge of the rupture
#'   (km).
#' @param hwflag Hanging-wall indicator (1 for hanging wall, 0 otherwise).
#' @param Prd Use 0 for PGA or a period from 0.01 to 2 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Rjb}, \code{Ztor},
#'   \code{ftype}, \code{dip}, \code{rupwidth}, \code{Rx}, \code{hwflag},
#'   \code{specT}, \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common001}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Cru.Com.001(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.001 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.001", environment())
  retvals <- .Fortran("S04_Crustal_Common001", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 002
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common002}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.002(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.002 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.002", environment())
  retvals <- .Fortran("S04_Crustal_Common002", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 003
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common003}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.003(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.003 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.003", environment())
  retvals <- .Fortran("S04_Crustal_Common003", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 004
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common004}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.004(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.004 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.004", environment())
  retvals <- .Fortran("S04_Crustal_Common004", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 005
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common005}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.005(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.005 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.005", environment())
  retvals <- .Fortran("S04_Crustal_Common005", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 006
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common006}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.006(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.006 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.006", environment())
  retvals <- .Fortran("S04_Crustal_Common006", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 007
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common007}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.007(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.007 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.007", environment())
  retvals <- .Fortran("S04_Crustal_Common007", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 008
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common008}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.008(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.008 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.008", environment())
  retvals <- .Fortran("S04_Crustal_Common008", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 009
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common009}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.009(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.009 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.009", environment())
  retvals <- .Fortran("S04_Crustal_Common009", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 010
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common010}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.010(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.010 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.010", environment())
  retvals <- .Fortran("S04_Crustal_Common010", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 011
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common011}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.011(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.011 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.011", environment())
  retvals <- .Fortran("S04_Crustal_Common011", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 012
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common012}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.012(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.012 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.012", environment())
  retvals <- .Fortran("S04_Crustal_Common012", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 013
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common013}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.013(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.013 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.013", environment())
  retvals <- .Fortran("S04_Crustal_Common013", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 014
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common014}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.014(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.014 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.014", environment())
  retvals <- .Fortran("S04_Crustal_Common014", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 015
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common015}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.015(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.015 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.015", environment())
  retvals <- .Fortran("S04_Crustal_Common015", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 016
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common016}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.016(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.016 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.016", environment())
  retvals <- .Fortran("S04_Crustal_Common016", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Crustal common form 017
#'
#' @inherit Cru.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_Crustal_Common017}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Cru.Com.017(Mag = 6, Rrup = 20, Rjb = 20, Ztor = 5, ftype = 0, Dip = 90,
#'             rupwidth = 20, Rx = 20, hwflag = 0, Prd = 0)
#'
#' @export
Cru.Com.017 <- function(Mag, Rrup, Rjb, Ztor, ftype=0, Dip, rupwidth, Rx, hwflag=0, Prd){
  check_inputs("Cru.Com.017", environment())
  retvals <- .Fortran("S04_Crustal_Common017", m=as.single(Mag), Rrup=as.single(Rrup), Rjb=as.single(Rjb),
                      ztor=as.single(Ztor), ftype=as.single(ftype), dip=as.single(Dip), Width=as.single(rupwidth),
                      Rx=as.single(Rx), HWFlag=as.integer(hwflag), specT=as.single(Prd),
                      lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Rjb", "Ztor", "ftype", "dip", "rupwidth", "Rx", "hwflag",
                      "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

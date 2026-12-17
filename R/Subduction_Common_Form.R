#' Intraslab common form 001
#'
#' Estimate ground motion and log standard deviation for one intraslab earthquake
#'   scenario. Each numbered function evaluates a separate coefficient set with
#'   fixed sigma of 0.65. No logic-tree weights are applied. Positive coefficient
#'   periods are 0.01, 0.2 and 2 s.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Ztor Depth to the top of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 2 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Ztor}, \code{specT},
#'   \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common001}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Sub.Intra.Com.001(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.001 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.001", environment())
  retvals <- .Fortran("S04_SubIntra_Common001", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 002
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common002}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.002(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.002 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.002", environment())
  retvals <- .Fortran("S04_SubIntra_Common002", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 003
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common003}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.003(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.003 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.003", environment())
  retvals <- .Fortran("S04_SubIntra_Common003", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 004
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common004}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.004(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.004 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.004", environment())
  retvals <- .Fortran("S04_SubIntra_Common004", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 005
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common005}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.005(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.005 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.005", environment())
  retvals <- .Fortran("S04_SubIntra_Common005", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 006
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common006}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.006(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.006 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.006", environment())
  retvals <- .Fortran("S04_SubIntra_Common006", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 007
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common007}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.007(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.007 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.007", environment())
  retvals <- .Fortran("S04_SubIntra_Common007", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 008
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common008}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.008(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.008 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.008", environment())
  retvals <- .Fortran("S04_SubIntra_Common008", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 009
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common009}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.009(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.009 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.009", environment())
  retvals <- .Fortran("S04_SubIntra_Common009", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 010
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common010}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.010(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.010 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.010", environment())
  retvals <- .Fortran("S04_SubIntra_Common010", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 011
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common011}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.011(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.011 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.011", environment())
  retvals <- .Fortran("S04_SubIntra_Common011", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 012
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common012}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.012(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.012 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.012", environment())
  retvals <- .Fortran("S04_SubIntra_Common012", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 013
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common013}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.013(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.013 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.013", environment())
  retvals <- .Fortran("S04_SubIntra_Common013", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 014
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common014}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.014(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.014 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.014", environment())
  retvals <- .Fortran("S04_SubIntra_Common014", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 015
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common015}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.015(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.015 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.015", environment())
  retvals <- .Fortran("S04_SubIntra_Common015", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 016
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common016}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.016(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.016 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.016", environment())
  retvals <- .Fortran("S04_SubIntra_Common016", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Intraslab common form 017
#'
#' @inherit Sub.Intra.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubIntra_Common017}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Intra.Com.017(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Intra.Com.017 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Intra.Com.017", environment())
  retvals <- .Fortran("S04_SubIntra_Common017", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 001
#'
#' Estimate ground motion and log standard deviation for one subduction interface
#'   earthquake scenario. Each numbered function evaluates a separate coefficient
#'   set with fixed sigma of 0.65. No logic-tree weights are applied. Positive
#'   coefficient periods are 0.01, 0.2 and 2 s.
#'
#' @param Mag Moment magnitude (Mw).
#' @param Rrup Shortest distance to the rupture surface (km).
#' @param Ztor Depth to the top of the rupture (km).
#' @param Prd Use 0 for PGA or a period from 0.01 to 2 seconds for spectral
#'   acceleration.
#'
#' @return A named list. For PGA and spectral acceleration, \code{lnY} is the
#'   natural log of the acceleration in gal. Use \code{exp(lnY - 6.89)} for the HAZ
#'   median in g. \code{sigma} is the log standard deviation. \code{iflag} is the
#'   native interpolation flag (1 when interpolation is reported).
#'   Returned fields are \code{mag}, \code{Rrup}, \code{Ztor}, \code{specT},
#'   \code{lnY}, \code{sigma}, \code{iflag}.
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common001}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @seealso \code{\link{predict_gmpe}}, \code{\link{GMPEhaz.model}}
#'
#' @examples
#' Sub.Inter.Com.001(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.001 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.001", environment())
  retvals <- .Fortran("S04_SubInter_Common001", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 002
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common002}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.002(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.002 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.002", environment())
  retvals <- .Fortran("S04_SubInter_Common002", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 003
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common003}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.003(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.003 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.003", environment())
  retvals <- .Fortran("S04_SubInter_Common003", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 004
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common004}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.004(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.004 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.004", environment())
  retvals <- .Fortran("S04_SubInter_Common004", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 005
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common005}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.005(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.005 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.005", environment())
  retvals <- .Fortran("S04_SubInter_Common005", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 006
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common006}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.006(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.006 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.006", environment())
  retvals <- .Fortran("S04_SubInter_Common006", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 007
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common007}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.007(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.007 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.007", environment())
  retvals <- .Fortran("S04_SubInter_Common007", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 008
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common008}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.008(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.008 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.008", environment())
  retvals <- .Fortran("S04_SubInter_Common008", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 009
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common009}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.009(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.009 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.009", environment())
  retvals <- .Fortran("S04_SubInter_Common009", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 010
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common010}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.010(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.010 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.010", environment())
  retvals <- .Fortran("S04_SubInter_Common010", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 011
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common011}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.011(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.011 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.011", environment())
  retvals <- .Fortran("S04_SubInter_Common011", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 012
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common012}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.012(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.012 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.012", environment())
  retvals <- .Fortran("S04_SubInter_Common012", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 013
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common013}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.013(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.013 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.013", environment())
  retvals <- .Fortran("S04_SubInter_Common013", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 014
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common014}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.014(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.014 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.014", environment())
  retvals <- .Fortran("S04_SubInter_Common014", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 015
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common015}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.015(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.015 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.015", environment())
  retvals <- .Fortran("S04_SubInter_Common015", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 016
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common016}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.016(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.016 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.016", environment())
  retvals <- .Fortran("S04_SubInter_Common016", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

#' Subduction interface common form 017
#'
#' @inherit Sub.Inter.Com.001 description params return seealso
#'
#' @references
#' Coefficients from \code{src/99_SSHACTW_Common.f}, routine
#'   \code{S04_SubInter_Common017}. For project context see the
#'   \href{https://sshac.ncree.org.tw/catalog.htm}{NCREE Taiwan SSHAC database}.
#'
#' @examples
#' Sub.Inter.Com.017(Mag = 6, Rrup = 20, Ztor = 5, Prd = 0)
#'
#' @export
Sub.Inter.Com.017 <- function(Mag, Rrup, Ztor, Prd){
  check_inputs("Sub.Inter.Com.017", environment())
  retvals <- .Fortran("S04_SubInter_Common017", m=as.single(Mag), Rrup=as.single(Rrup), ztor=as.single(Ztor),
                      specT=as.single(Prd), lnY=as.single(0.1), sigma=as.single(0), iflag=as.integer(0))

  names(retvals) <- c("mag", "Rrup", "Ztor", "specT", "lnY", "sigma", "iflag")

  check_result(retvals)
}

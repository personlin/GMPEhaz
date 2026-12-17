#' Ground motion prediction equations from HAZ
#'
#' Evaluate a ground motion prediction equation (GMPE) at one site for
#' one earthquake, or compare scenarios with \code{\link{predict_gmpe}}.
#' These functions wrap Fortran routines from Norman Abrahamson's HAZ code.
#'
#' @section Choosing a model:
#' Use \code{\link{GMPEhaz.model}} to filter by source setting and period,
#' then check the publication for applicable magnitude, distance, site and
#' region ranges. Start with \code{\link{BSSA14}} for a crustal example or
#' \code{\link{LL08}} for a Taiwan subduction example. The \code{cnames.*}
#' data objects list argument names in call order.
#'
#' @section Reading results:
#' For acceleration, use \code{Prd = 0} for PGA or a supported positive
#' oscillator period in seconds for spectral acceleration. Scalar model
#' functions return \code{lnY} on the natural-log scale in gal. The HAZ
#' conversion is \code{exp(lnY - 6.89)} for a median in g. Negative codes
#' are model specific. \code{\link{atten2}} uses a legacy linear scale.
#' Log standard deviations describe conditional variability. The functions
#' do not assign model weights or integrate event rates into hazard curves.
#'
#' @references
#' Abrahamson, N. \href{https://github.com/abrahamson/HAZ}{HAZ source code}.
#' Cite the package with \code{citation("GMPEhaz")} and the model paper or
#' report listed on the corresponding function page.
#' @examples
#' get.GMPE.prd(c("BSSA14", "LL08"))
#' predict_gmpe("LL08Rock", Mag = 6, Rrup = 20, depth = 10, ftype = 0, Prd = 0)
#' @name GMPEhaz
#' @useDynLib GMPEhaz, .registration = TRUE
"_PACKAGE"

.onUnload <- function(libpath) {
  library.dynam.unload("GMPEhaz", libpath)
}

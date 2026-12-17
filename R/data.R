#' Positive oscillator periods for plotting spectra
#'
#' A numerical grid in seconds. Restrict it to the interval reported by
#' \code{\link{get.GMPE.prd}} before calling a model. Intermediate periods
#' may require interpolation by the native routine.
#' @format A numeric vector of 105 periods from 0.01 to 10 seconds.
#' @examples
#' limits <- get.GMPE.prd("LL08")
#' head(periods.T[periods.T <= limits$period.max])
"periods.T"

#' Model catalogue and supported intensity measures
#'
#' The catalogue covers all scalar wrappers, including regional variants
#' and numbered common forms. Several wrappers share a parent equation.
#' Treat the regional and source labels as a starting point for selection.
#' The calibration domain must be checked against the original publication.
#' @format A data frame with one row per wrapper. Indicator columns use
#'   1 for yes and 0 for no.
#' \describe{
#'   \item{name}{Case-sensitive R function name.}
#'   \item{fortran_name}{Registered native routines, separated by commas.
#'     Names prefixed with \code{r_} are numeric adapters for HAZ routines.}
#'   \item{crustal, subduction_interface, subduction_intraslab}{Source setting
#'     indicators. More than one may apply.}
#'   \item{region, Taiwan}{Region label and Taiwan implementation indicator.}
#'   \item{PGA, PGV, PGD}{Peak acceleration, velocity and displacement
#'     indicators. NCREE2011 uses the 0.01 s coefficients for PGA.}
#'   \item{period.min, period.max}{Inclusive spectral acceleration limits in
#'     seconds. Both are missing for the PGA-only model Loh96.}
#'   \item{special.period, special.measure}{Negative code accepted by the
#'     wrapper and the corresponding source label. Missing if unsupported.
#'     Chao2017 uses -2 for raw maximum PGA and Chao2018 uses -2 for PGV.}
#' }
#' @source Original model inventory in \code{data-raw/GMPE_list.xlsx},
#'   reconciled with the R signatures and bundled Fortran coefficient tables.
#' @seealso \code{\link{get.GMPE.prd}}, \code{\link{predict_gmpe}}
#' @examples
#' subset(GMPEhaz.model, Taiwan == 1 & subduction_interface == 1 &
#'          period.max >= 5, select = c(name, period.min, period.max))
"GMPEhaz.model"

#' Model input names in argument order
#'
#' Each \code{cnames.*} vector contains the formal argument names of the
#' corresponding scalar model, including optional inputs. Use it to select
#' columns for a batch run. For defaults, inspect \code{formals()}.
#' The historical vector \code{cnames.LL08.E04} remains available for older
#' input files. There is no exported model of that name.
#' @format Character vectors, one per model and one legacy vector.
#' @name cnames
#' @docType data
#' @aliases cnames.AB03 cnames.AC10 cnames.AGA16.tw.C01 cnames.AGA16.tw.F10
#' @aliases cnames.AM09 cnames.ASB14 cnames.ASB14.tw.B01 cnames.ASB14.tw.C01
#' @aliases cnames.ASB14.tw.E02 cnames.ASK14 cnames.ASK14.tw.B01
#' @aliases cnames.ASK14.tw.C01 cnames.ASK14.tw.E03 cnames.Arroyo2010
#' @aliases cnames.BCHydroSub2018Global cnames.BCHydroSub2018SouthAM
#' @aliases cnames.BCHydroSub2018TW cnames.BCHydroSubV3 cnames.BI14
#' @aliases cnames.BI14.tw.B01 cnames.BI14.tw.C01 cnames.BI14.tw.E02 cnames.BSSA14
#' @aliases cnames.BSSA14.tw.B01 cnames.BSSA14.tw.C01 cnames.BSSA14.tw.E02
#' @aliases cnames.CB14 cnames.CB14.tw.C01 cnames.CB14.tw.E05 cnames.CY08
#' @aliases cnames.CY14 cnames.CY14.tw.B01 cnames.CY14.tw.C01 cnames.CY14.tw.E04
#' @aliases cnames.Camp03H cnames.Chao2017 cnames.Chao2018 cnames.Cru.Com.001
#' @aliases cnames.Cru.Com.002 cnames.Cru.Com.003 cnames.Cru.Com.004
#' @aliases cnames.Cru.Com.005 cnames.Cru.Com.006 cnames.Cru.Com.007
#' @aliases cnames.Cru.Com.008 cnames.Cru.Com.009 cnames.Cru.Com.010
#' @aliases cnames.Cru.Com.011 cnames.Cru.Com.012 cnames.Cru.Com.013
#' @aliases cnames.Cru.Com.014 cnames.Cru.Com.015 cnames.Cru.Com.016
#' @aliases cnames.Cru.Com.017 cnames.GK16 cnames.Garcia05 cnames.Gregor06
#' @aliases cnames.I14 cnames.I14.tw.B01 cnames.I14.tw.C01 cnames.I14.tw.E04
#' @aliases cnames.KAAH15 cnames.Kanno06 cnames.LL08 cnames.LL08.C02
#' @aliases cnames.LL08.E04 cnames.LL08.F04 cnames.LL08Rock cnames.LL08Soil
#' @aliases cnames.Lin09 cnames.Lin11 cnames.Lin11Rock cnames.Lin11Soil
#' @aliases cnames.Loh96 cnames.MBR17 cnames.Mcverry2006Sub cnames.NCREE2011
#' @aliases cnames.PhungCru17 cnames.PhungCru18 cnames.PhungSub17
#' @aliases cnames.PhungSub18 cnames.Sinotech12 cnames.Sub.Inter.Com.001
#' @aliases cnames.Sub.Inter.Com.002 cnames.Sub.Inter.Com.003
#' @aliases cnames.Sub.Inter.Com.004 cnames.Sub.Inter.Com.005
#' @aliases cnames.Sub.Inter.Com.006 cnames.Sub.Inter.Com.007
#' @aliases cnames.Sub.Inter.Com.008 cnames.Sub.Inter.Com.009
#' @aliases cnames.Sub.Inter.Com.010 cnames.Sub.Inter.Com.011
#' @aliases cnames.Sub.Inter.Com.012 cnames.Sub.Inter.Com.013
#' @aliases cnames.Sub.Inter.Com.014 cnames.Sub.Inter.Com.015
#' @aliases cnames.Sub.Inter.Com.016 cnames.Sub.Inter.Com.017
#' @aliases cnames.Sub.Intra.Com.001 cnames.Sub.Intra.Com.002
#' @aliases cnames.Sub.Intra.Com.003 cnames.Sub.Intra.Com.004
#' @aliases cnames.Sub.Intra.Com.005 cnames.Sub.Intra.Com.006
#' @aliases cnames.Sub.Intra.Com.007 cnames.Sub.Intra.Com.008
#' @aliases cnames.Sub.Intra.Com.009 cnames.Sub.Intra.Com.010
#' @aliases cnames.Sub.Intra.Com.011 cnames.Sub.Intra.Com.012
#' @aliases cnames.Sub.Intra.Com.013 cnames.Sub.Intra.Com.014
#' @aliases cnames.Sub.Intra.Com.015 cnames.Sub.Intra.Com.016
#' @aliases cnames.Sub.Intra.Com.017 cnames.Youngs97Rock cnames.Youngs97Soil
#' @aliases cnames.Zh06 cnames.Zh16Cru cnames.Zh16Inter cnames.Zh16Slab
#' @aliases cnames.Zh16Sub
#' @examples
#' cnames.LL08Rock
#' identical(cnames.ASK14, names(formals(ASK14)))
#' @seealso \code{\link{GMPEhaz.model}}, \code{\link{predict_gmpe}}
NULL

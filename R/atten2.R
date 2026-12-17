#' Draw attenuation curves and response spectra
#'
#' Legacy acceleration interface. For a consistent natural-log output and
#' explicit units use \code{\link{predict_gmpe}}.
#'
#' @param GMPEname One name from \code{\link{GMPEhaz.model}}.
#' @param Periods Zero for PGA or positive oscillator periods in seconds.
#' @param Mag Earthquake magnitude on the scale used by the model.
#' @param Rrup Rupture distance in km for models that accept this argument.
#'   Omit for models requiring only \code{Rjb}. Distances are never substituted.
#' @param Ztor Depth to top of rupture in km, where applicable.
#' @param RV Legacy reverse-fault indicator for \code{\link{Camp03H}}.
#'   Supply \code{Frv} instead if preferred.
#' @param depth Hypocentral depth in km for models with this input.
#' @param ftype Model-specific fault or subduction event code.
#' @param plot If \code{TRUE}, print a lattice plot. The horizontal axis uses
#'   the first varying distance, period or magnitude. If only other inputs
#'   vary, the axis shows the scenario number. A single scenario is a point.
#' @param ... Additional named inputs required by the chosen model.
#' @return A data frame with one row per scenario. For historical compatibility
#'   \strong{the column named \code{lnY} contains linear acceleration in g}.
#'   \code{sigma} remains on the natural-log scale.
#' @details Scalars are repeated. Longer vectors are paired row by row.
#'   The legacy arguments \code{Rrup}, \code{depth}, \code{Ztor}, \code{RV}
#'   and \code{ftype} are ignored where the model has no corresponding input.
#'   Negative special codes are unavailable through this acceleration interface.
#' @examples
#' atten2("LL08Rock", 0, Mag = c(6, 7), Rrup = 20, depth = 10)
#' atten2("LL08Soil", c(0, 0.1, 0.2, 0.5, 1, 2), 6, 20, depth = 10, plot = TRUE)
#' atten2("BSSA14", 0, Mag = 6.5, Rjb = c(10, 20, 40), Vs30 = 760, Z1.0 = 0.5)
#' @importFrom lattice xyplot
#' @export
atten2 <- function(GMPEname, Periods, Mag, Rrup, Ztor = 0, RV = 0, depth,
                   ftype = 0, plot = FALSE, ...) {
  fields <- names(formals(model_function(GMPEname)))
  if (!is.logical(plot) || length(plot) != 1L || is.na(plot))
    stop("plot must be TRUE or FALSE.", call. = FALSE)
  if (!is.numeric(Periods) || !length(Periods) || !is.null(dim(Periods)) ||
      any(!is.finite(Periods)) || any(Periods < 0))
    stop("Periods must be finite and non-negative.", call. = FALSE)

  inputs <- list(Mag = Mag, Ztor = Ztor, ftype = ftype)
  if (!missing(Rrup)) inputs$Rrup <- Rrup
  if (!missing(depth)) inputs$depth <- depth
  extra <- list(...)
  if ("Frv" %in% fields && !"Frv" %in% names(extra)) inputs$Frv <- RV
  if ("Prd" %in% fields) {
    inputs$Prd <- Periods
  } else {
    if (any(Periods != 0)) stop(GMPEname, " supports PGA only.", call. = FALSE)
    if (length(Periods) > 1L && length(Mag) == 1L)
      inputs$Mag <- rep(Mag, length(Periods))
    if (length(Periods) > 1L && length(inputs$Mag) != length(Periods))
      stop("Periods and Mag must have compatible lengths.", call. = FALSE)
  }
  args <- c(inputs[intersect(names(inputs), fields)], extra)
  vals <- do.call(predict_gmpe, c(list(model = GMPEname), args))
  vals$lnY <- vals$median_g
  vals$median_g <- NULL

  if (plot) {
    labels <- c(Rrup = "Rupture distance (km)", Rjb = "Joyner-Boore distance (km)",
                Rseis = "Seismogenic distance (km)", Rhypo = "Hypocentral distance (km)",
                specT = "Period (s)", mag = "Magnitude", scenario = "Scenario")
    if (GMPEname %in% c("LL08", "LL08Rock", "LL08Soil"))
      labels["Rrup"] <- labels["Rhypo"]
    axis <- if (nrow(vals) == 1L) "mag" else "scenario"
    for (key in intersect(names(labels), names(vals))) {
      if (length(unique(vals[[key]])) > 1L) {
        axis <- key
        break
      }
    }
    x <- if (axis == "scenario") seq_len(nrow(vals)) else vals[[axis]]
    data <- data.frame(x = x, y = vals$lnY)
    logarithmic <- !axis %in% c("mag", "scenario") && all(data$x > 0)
    print(xyplot(y ~ x, data = data[order(data$x), ], main = GMPEname,
                 type = if (nrow(data) == 1L) "p" else "b",
                 xlab = labels[[axis]], ylab = "Median acceleration (g)",
                 scales = list(x = list(log = logarithmic), y = list(log = TRUE))))
  }
  vals
}

# Called before any local variables are created in a scalar model wrapper.
# Fortran consumes scalar REALs. Passing an R vector silently uses its first
# element, and an empty vector leaves no storage for the native routine.
check_inputs <- function(model, frame) {
  args <- as.list(frame)
  tab <- GMPEhaz::GMPEhaz.model
  i <- match(model, tab$name)
  for (key in names(args)) {
    x <- args[[key]]
    if (length(x) != 1L || !is.numeric(x) || !is.finite(x) ||
        !is.null(dim(x)) || abs(x) > 3.40282346e38) {
      stop(model, " requires one finite numeric value for ", key,
           ". Use predict_gmpe() for multiple scenarios.", call. = FALSE)
    }
    if (key %in% c("Rrup", "Rjb", "Rseis", "Rhypo", "Ztor", "depth",
                   "Z1.0", "Z1.5", "Z2.5", "Ry0") && x < 0)
      stop(key, " must be non-negative.", call. = FALSE)
    if (key %in% c("Vs30", "rupwidth", "q0") && x <= 0)
      stop(key, " must be positive.", call. = FALSE)
    if (key %in% c("hwflag", "Vs30_class", "msasflag", "basinflag", "forearc",
                   "sourcetype", "Sc", "Sd", "Se", "Svfs", "Ssr", "Sfr",
                   "Frv", "Fth") && !x %in% 0:1)
      stop(key, " must be 0 or 1.", call. = FALSE)
  }

  p <- args$Prd
  if (!is.null(p) && p != 0 && !p %in% tab$special.period[i] &&
      (p < tab$period.min[i] || p > tab$period.max[i])) {
    stop("Period out of range for ", model, ". Use 0, ",
         if (!is.na(tab$special.period[i])) paste0(tab$special.period[i], ", "),
         "or ", tab$period.min[i], " to ", tab$period.max[i], " seconds.",
         call. = FALSE)
  }
  if (!is.null(args$Dip) && (args$Dip <= 0 || args$Dip > 90))
    stop("Dip must be in (0, 90] degrees.", call. = FALSE)
  if (!is.null(args$ftype)) {
    sub <- tab$crustal[i] == 0 || isTRUE(args$sourcetype == 1)
    allowed <- if (sub) 0:1 else if (startsWith(model, "Chao")) -1:1 else c(-1, -0.5, 0, 0.5, 1)
    if (!args$ftype %in% allowed)
      stop("Invalid ftype for ", model, ". Use ", paste(allowed, collapse = ", "), ".", call. = FALSE)
  }
  if ((startsWith(model, "Chao") || startsWith(model, "PhungSub")) && args$Z1.0 <= 0)
    stop("Z1.0 must be positive for ", model, ".", call. = FALSE)
  if (!is.null(args$regionflag)) {
    last <- if (model == "CY08") 0 else if (startsWith(model, "ASK") ||
      startsWith(model, "CB14")) 3 else if (startsWith(model, "CY14") ||
      startsWith(model, "BSSA")) 2 else 1
    if (!args$regionflag %in% 0:last)
      stop("Invalid regionflag for ", model, ".", call. = FALSE)
  }
  if (!is.null(args$sclass) && !args$sclass %in% 0:4)
    stop("sclass must be an integer from 0 to 4.", call. = FALSE)
  if (!is.null(args$sourceclass)) {
    allowed <- switch(model, Zh16Sub = 1:2, Zh16Cru = c(0, 3), 0:2)
    if (!args$sourceclass %in% allowed)
      stop("Invalid sourceclass for ", model, ".", call. = FALSE)
  }
  if (sum(args$Sc, args$Sd, args$Se) > 1 || sum(args$Svfs, args$Ssr, args$Sfr) > 1 ||
      sum(args$Frv, args$Fth) > 1)
    stop("Choose at most one site class and one fault mechanism.", call. = FALSE)
  invisible(NULL)
}

check_result <- function(x) {
  if (!is.finite(x$lnY) || !is.finite(x$sigma) || x$sigma <= 0 ||
      any(!is.finite(x$phi)) || any(!is.finite(x$tau)))
    stop("The native model did not return a valid prediction. Check the scenario inputs.",
         call. = FALSE)
  x
}

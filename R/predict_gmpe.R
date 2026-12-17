#' Calculate ground motion for a set of scenarios
#'
#' Evaluate any model in \code{\link{GMPEhaz.model}}. Supply the arguments of
#' its scalar function by name. Short names and partial matches are rejected.
#'
#' @param model One case-sensitive model name, for example \code{"LL08Rock"}.
#' @param ... Named numeric vectors, one per model input. Scalars are repeated
#'   across all rows. Other inputs must have the same length. If you need all
#'   combinations, build them explicitly with \code{\link{expand.grid}}.
#' @return A data frame with one row per scenario in input order. It contains
#'   the scalar model's fields, including \code{lnY} (native natural-log
#'   prediction) and \code{sigma} (log standard deviation). The additional
#'   \code{median_g} column is \code{exp(lnY - 6.89)} for PGA and spectral
#'   acceleration. For negative special codes it is \code{NA}, since these
#'   outputs require model-specific interpretation.
#' @details Use \code{Prd = 0} for PGA, except for \code{\link{Loh96}}, which
#'   takes no period. For positive periods see \code{\link{get.GMPE.prd}}.
#'   Model arguments can be inspected with \code{args(LL08Rock)} or the
#'   matching input vector, for example \code{cnames.LL08Rock}.
#' @seealso \code{\link{atten2}}, \code{\link{GMPEhaz}}
#' @examples
#' predict_gmpe("LL08Rock", Mag = 6, Rrup = c(20, 40), depth = 10,
#'              ftype = 0, Prd = 0)
#' predict_gmpe("BSSA14", Mag = 6.5, Rjb = 20, Vs30 = 760,
#'              Z1.0 = 0.5, Prd = c(0.1, 0.2, 1))
#' @export
predict_gmpe <- function(model, ...) {
  fun <- model_function(model)
  inputs <- list(...)
  fields <- formals(fun)
  keys <- names(inputs)
  if (!length(inputs) || is.null(keys) || any(!nzchar(keys)) || anyDuplicated(keys))
    stop("Supply each model input by name exactly once.", call. = FALSE)
  extra <- setdiff(keys, names(fields))
  if (length(extra))
    stop("Unknown input for ", model, ": ", paste(extra, collapse = ", "), call. = FALSE)
  required <- names(fields)[vapply(fields, identical, logical(1), quote(expr = ))]
  missing <- setdiff(required, keys)
  if (length(missing))
    stop("Missing input for ", model, ": ", paste(missing, collapse = ", "), call. = FALSE)

  sizes <- lengths(inputs)
  n <- max(sizes)
  if (any(sizes == 0L) || any(sizes != 1L & sizes != n))
    stop("Inputs must have length one or a common positive length.", call. = FALSE)
  for (key in keys) {
    x <- inputs[[key]]
    if (!is.numeric(x) || !is.null(dim(x)) || any(!is.finite(x)))
      stop(key, " must be a finite numeric vector.", call. = FALSE)
  }

  varying <- which(sizes > 1L)
  args <- inputs
  # The first prediction defines the model-specific column layout.
  # Fill one matrix instead of retaining a list of all intermediate results.
  tryCatch({
    for (i in seq_len(n)) {
      for (j in varying) args[[j]] <- inputs[[j]][[i]]
      row <- do.call(fun, args)
      if (i == 1L)
        result <- matrix(NA_real_, n, length(row), dimnames = list(NULL, names(row)))
      result[i, ] <- unlist(row, use.names = FALSE)
    }
  }, error = function(e) {
    stop(model, " row ", i, ": ", conditionMessage(e), call. = FALSE)
  })
  out <- as.data.frame(result)
  out$median_g <- exp(out$lnY - 6.89)
  if (!is.null(out$specT)) out$median_g[out$specT < 0] <- NA_real_
  out
}

model_function <- function(model) {
  if (length(model_index(model)) != 1L)
    stop("Choose exactly one GMPE.", call. = FALSE)
  get(model, envir = environment(model_function), inherits = FALSE)
}

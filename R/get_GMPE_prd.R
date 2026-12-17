#' Look up spectral acceleration period limits
#'
#' Find the shortest and longest supported positive periods in seconds.
#' The bounds are inclusive. Peak measures use separate codes in
#' \code{\link{GMPEhaz.model}} and are excluded from these bounds.
#'
#' @param GMPE One or more case-sensitive model names, in the desired order.
#' @return A data frame with columns \code{period.min} and \code{period.max}.
#'   Repeated requests retain their order. Both limits are \code{NA} for
#'   \code{\link{Loh96}}, which only predicts PGA.
#' @seealso \code{\link{periods.T}}, \code{\link{predict_gmpe}}
#' @examples
#' get.GMPE.prd("ASK14")
#' get.GMPE.prd(c("LL08", "Cru.Com.001", "Loh96"))
#' @export
get.GMPE.prd <- function(GMPE) {
  rows <- model_index(GMPE)
  GMPEhaz::GMPEhaz.model[rows, c("period.min", "period.max"), drop = FALSE]
}

model_index <- function(model) {
  if (!is.character(model) || !length(model) || anyNA(model) ||
      any(!nzchar(model)) || !is.null(dim(model))) {
    stop("Supply non-empty model names from GMPEhaz.model$name.", call. = FALSE)
  }
  i <- match(model, GMPEhaz::GMPEhaz.model$name)
  if (anyNA(i)) {
    stop("Unknown GMPE: ", paste(unique(model[is.na(i)]), collapse = ", "),
         ". See GMPEhaz.model$name for available models.", call. = FALSE)
  }
  i
}

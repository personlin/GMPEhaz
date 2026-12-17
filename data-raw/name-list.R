# Sourced by GMPE-models.R. These are ordered input names, not output fields.
inputs <- new.env(parent = emptyenv())
for (model in models) {
  inputs[[paste0("cnames.", model)]] <- names(formals(wrappers[[model]]))
}
# Retain the historical data object for scripts reading older input tables.
inputs$cnames.LL08.E04 <- inputs$cnames.LL08.C02
save(list = ls(inputs), file = "data/cnames.rda", envir = inputs, version = 2)

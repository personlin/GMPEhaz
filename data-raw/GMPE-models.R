# Run from the package root after changing a model or its signature.
# The spreadsheet is the original inventory. Resolve R and native names from
# source so an installed (possibly older) copy of GMPEhaz is never consulted.
wrappers <- new.env(parent = baseenv())
for (file in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  sys.source(file, envir = wrappers)
}
GMPEhaz.model <- as.data.frame(readxl::read_xlsx("data-raw/GMPE_list.xlsx"))
GMPEhaz.model <- subset(GMPEhaz.model, name != "LL08.E04")
for (family in c("Cru", "Sub.Inter", "Sub.Intra")) {
  common <- data.frame(
    name = sprintf("%s.Com.%03d", family, 1:17), fortran_name = NA_character_,
    crustal = as.integer(family == "Cru"),
    subduction_interface = as.integer(family == "Sub.Inter"),
    subduction_intraslab = as.integer(family == "Sub.Intra"),
    region = "Taiwan", Taiwan = 1, PGA = 1, PGV = 0, PGD = 0,
    period.min = 0.01, period.max = 2
  )
  GMPEhaz.model <- rbind(GMPEhaz.model, common)
}
rownames(GMPEhaz.model) <- NULL
models <- GMPEhaz.model$name
stopifnot(!anyDuplicated(models))
GMPEhaz.model$fortran_name <- unname(vapply(models, function(model) {
  code <- paste(deparse(body(wrappers[[model]])), collapse = " ")
  calls <- regmatches(code, gregexpr('[.]Fortran\\("[^"]+"', code))[[1]]
  stopifnot(length(calls) > 0)
  paste(sub('^.*"([^"]+)"$', "\\1", calls), collapse = ", ")
}, character(1)))
GMPEhaz.model$PGA <- 1
GMPEhaz.model$PGV[models == "ASB14"] <- 1
# The negative code has different meanings in the two Chao routines.
chao <- models %in% c("Chao2017", "Chao2018")
GMPEhaz.model$PGV[models == "Chao2018"] <- 1
GMPEhaz.model$PGD[chao] <- 0
GMPEhaz.model$special.period <- ifelse(chao, -2, ifelse(GMPEhaz.model$PGV == 1, -1, NA_real_))
GMPEhaz.model$special.measure <- ifelse(models == "Chao2017", "PGAraw,max",
                                        ifelse(GMPEhaz.model$PGV == 1, "PGV", NA_character_))
GMPEhaz.model$period.max[models == "PhungCru18"] <- 10
GMPEhaz.model$region[models == "AB03"] <- "Global"
GMPEhaz.model$region[models == "Arroyo2010"] <- "Mexico"
GMPEhaz.model$region[models %in% c("ASK14", "BSSA14", "CB14", "CY14", "I14", "CY08")] <- "Active crust"
GMPEhaz.model$region[grepl("[.]tw[.]", models)] <- "Taiwan"
save(GMPEhaz.model, file = "data/GMPEhaz.model.rda", version = 2)
source("data-raw/name-list.R", local = TRUE)

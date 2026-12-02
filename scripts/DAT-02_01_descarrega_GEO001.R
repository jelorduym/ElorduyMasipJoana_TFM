# ==========================================
# DAT-02.1 - Adquisició i verificació de GEO001
# Font: Idescat i ICGC - Seccions censals
# Període: 2015-2025
# ==========================================

# Adquisició manual dels ZIP Shapefile des del portal oficial de l'ICGC:
# https://www.icgc.cat/ca/Geoinformacio-i-mapes/Dades-i-productes/Geoinformacio-cartografica/Seccions-censals
# Es conserven els originals anuals complets, sense descomprimir ni filtrar.

# 1. Localitzar els originals
carpeta <- "dades/originals/GEO001"
anys <- 2015:2025

dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

fitxers <- list.files(
  carpeta,
  pattern = "\\.zip$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(fitxers) != length(anys)) {
  stop(
    "GEO001: s'esperen 11 ZIP anuals (2015-2025); localitzats: ",
    length(fitxers),
    ". Descarregueu-los des del portal oficial de l'ICGC."
  )
}

# 2. Identificar l'any per la data de referència del fitxer
any_fitxer <- vapply(basename(fitxers), function(nom) {
  candidats <- anys[vapply(anys, function(any) {
    grepl(paste0(any, "0101"), nom, fixed = TRUE)
  }, logical(1))]

  if (length(candidats) != 1L) {
    stop("No es pot identificar un únic any al ZIP: ", nom)
  }
  candidats
}, integer(1))

stopifnot(setequal(any_fitxer, anys), !anyDuplicated(any_fitxer))
ordre <- order(any_fitxer)
fitxers <- fitxers[ordre]
any_fitxer <- any_fitxer[ordre]

# 3. Verificar que els ZIP contenen els components bàsics del Shapefile
stopifnot(all(file.info(fitxers)$size > 0))

components <- t(vapply(fitxers, function(fitxer) {
  noms_interns <- utils::unzip(fitxer, list = TRUE)$Name
  extensions <- tolower(tools::file_ext(noms_interns))
  c(
    shp = any(extensions == "shp"),
    shx = any(extensions == "shx"),
    dbf = any(extensions == "dbf"),
    prj = any(extensions == "prj")
  )
}, logical(4)))

stopifnot(all(components[, c("shp", "shx", "dbf")]))

# 4. Resum de l'adquisició
resum <- data.frame(
  any = any_fitxer,
  fitxer = basename(fitxers),
  mida_MB = round(file.info(fitxers)$size / 1024^2, 2),
  md5 = unname(tools::md5sum(fitxers)),
  shp = components[, "shp"],
  shx = components[, "shx"],
  dbf = components[, "dbf"],
  prj = components[, "prj"],
  row.names = NULL
)

cat("DAT-02.1 - ADQUISICIÓ GEO001\n")
print(resum, row.names = FALSE)
cat("ZIP originals verificats:", nrow(resum), "de", length(anys), "\n")
cat("MD5: calculats; registre pendent de DAT-02.3\n")
cat("Originals conservats sense modificacions.\n")

# ==========================================
# DAT-02.3 - Registre de procedència de F015
# Font: Open Data BCN - Locals cadastrals segons ús i destinació
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F015"
sortida <- "metadades/registre_procedencia_F015.csv"
noms <- ifelse(
  anys <= 2017,
  paste0(anys, "_Loc_tip_des.csv"),
  paste0(anys, "_Locals_us_desti.csv")
)
rutes <- file.path(carpeta, noms)
columnes <- c("id_font", "any", "fitxer", "url", "ruta_local", "md5")

# 1. Comprovar els originals, sense modificar-los
stopifnot(all(file.exists(rutes)))
mides <- unname(as.numeric(file.info(rutes)$size))
stopifnot(all(!is.na(mides) & mides > 0))
md5_actual <- unname(as.character(tools::md5sum(rutes)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5_actual)))

# 2. Recuperar la procedència registrada o consultar el catàleg CKAN
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=est-cadastre-locals-us-desti"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  idx <- match(noms, recursos$name)
  stopifnot(!anyNA(idx), !anyDuplicated(recursos$name[idx]))
  seleccio <- recursos[idx, , drop = FALSE]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  registre <- data.frame(
    id_font = rep("F015", length(anys)),
    any = as.character(anys),
    fitxer = noms,
    url = as.character(seleccio$url),
    ruta_local = rutes,
    md5 = md5_actual,
    stringsAsFactors = FALSE
  )
}

# 3. Validar identificadors, recursos i integritat
stopifnot(
  identical(names(registre), columnes),
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("F015", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(!is.na(registre$url) & grepl("^https://", registre$url)),
  identical(registre$md5, md5_actual)
)

# 4. Crear el registre només la primera vegada
if (!file.exists(sortida)) {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
} else {
  cat("Registre existent: integritat verificada, sense modificacions.\n")
}

# 5. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F015\n")
print(data.frame(
  any = anys,
  fitxer = noms,
  mida_kb = round(mides / 1024, 1),
  md5 = md5_actual
), row.names = FALSE)
cat("Anualitats registrades:", length(anys), "de", length(anys), "\n")
cat("Registre:", sortida, "\n")
cat("Originals modificats: NO\n")
cat("Validació de procedència completada correctament.\n")

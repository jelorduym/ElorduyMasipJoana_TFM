# ==========================================
# DAT-02.3 - Registre de procedència de F003
# Font: Open Data BCN
# Període: 2015-2023
# ==========================================

anys <- 2015:2023
carpeta <- "dades/originals/F003"
sortida <- "metadades/registre_procedencia_F003.csv"
noms <- paste0(anys, "_renda_disponible_llars_per_persona.csv")
rutes <- file.path(carpeta, noms)
columnes <- c("id_font", "any", "fitxer", "url", "ruta_local", "md5")

# 1. Comprovar els fitxers originals
stopifnot(all(file.exists(rutes)))
mides <- file.info(rutes)$size
stopifnot(all(!is.na(mides) & mides > 0))
md5_actual <- unname(as.character(tools::md5sum(rutes)))
stopifnot(
  all(grepl("^[a-f0-9]{32}$", md5_actual)),
  length(unique(md5_actual)) == length(anys)
)

# 2. Llegir el registre existent o identificar els recursos oficials
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=renda-disponible-llars-bcn"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  seleccio <- recursos[match(noms, recursos$name), ]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  registre <- data.frame(
    id_font = rep("F003", length(anys)),
    any = as.character(anys),
    fitxer = noms,
    url = seleccio$url,
    ruta_local = rutes,
    md5 = md5_actual,
    stringsAsFactors = FALSE
  )
}

# 3. Validar la procedència i impedir canvis silenciosos
stopifnot(
  identical(names(registre), columnes),
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("F003", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(grepl("^https://", registre$url)),
  identical(registre$md5, md5_actual)
)

# 4. Desar només si encara no existeix el registre
if (!file.exists(sortida)) {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
} else {
  cat("Registre existent: integritat verificada, sense modificacions.\n")
}

# 5. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F003\n")
cat("Anualitats:", length(anys), "(2015-2023)\n")
cat("MD5 verificats i diferents:", length(unique(md5_actual)), "de", length(anys), "\n")
cat("Registre:", sortida, "\n")
cat("Validació de procedència completada correctament.\n")

# ==========================================
# DAT-02.3 - Registre de procedència de F003-ALT
# Font: INE - Atles de distribució de renda de les llars (ADRH)
# Període: 2015-2024 (cobertura publicada, pendent de verificar)
# ==========================================

# 1. Identificar l'original i la font oficial
carpeta <- "dades/originals/F003-ALT"
fitxer <- "30896.csv"
ruta <- file.path(carpeta, fitxer)
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/30896.csv"
sortida <- "metadades/registre_procedencia_F003-ALT.csv"
columnes <- c("id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5")

# 2. Comprovar l'original i calcular-ne l'empremta
stopifnot(file.exists(ruta))
mida <- file.info(ruta)$size
stopifnot(!is.na(mida), mida > 0)
md5_actual <- unname(as.character(tools::md5sum(ruta)))
stopifnot(grepl("^[a-f0-9]{32}$", md5_actual))

# 3. Crear el registre o llegir-ne la versió existent
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )
} else {
  registre <- data.frame(
    id_font = "F003-ALT",
    taula_ine = "30896",
    fitxer = fitxer,
    url = url,
    ruta_local = ruta,
    md5 = md5_actual,
    stringsAsFactors = FALSE
  )
}

# 4. Validar la procedència i impedir canvis silenciosos
stopifnot(
  identical(names(registre), columnes),
  nrow(registre) == 1L,
  identical(registre$id_font, "F003-ALT"),
  identical(registre$taula_ine, "30896"),
  identical(registre$fitxer, fitxer),
  identical(registre$url, url),
  identical(registre$ruta_local, ruta),
  identical(registre$md5, md5_actual)
)

# 5. Desar només si no existeix
if (!file.exists(sortida)) {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
} else {
  cat("Registre existent: integritat verificada, sense modificacions.\n")
}

# 6. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F003-ALT\n")
cat("Taula INE:", registre$taula_ine, "\n")
cat("Original registrat: 1 de 1\n")
cat("MD5:", md5_actual, "\n")
cat("Registre:", sortida, "\n")
cat("Cobertura temporal: pendent de verificar a DAT-02.2\n")
cat("Validació de procedència completada correctament.\n")

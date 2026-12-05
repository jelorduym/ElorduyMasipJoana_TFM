# ==========================================
# DAT-02.3 - Registre de procedència de F017
# Font: INE - IPC provincial, mitjanes anuals (taula 76154)
# Període del TFM: 2015-2025
# ==========================================

# 1. Identificar l'original i la font oficial
carpeta <- "dades/originals/F017"
nom <- "76154.csv"
ruta <- file.path(carpeta, nom)
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/76154.csv"
sortida <- "metadades/registre_procedencia_F017.csv"
columnes <- c("id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5")

# 2. Verificar el fitxer original sense modificar-lo
stopifnot(file.exists(ruta))
mida <- unname(as.numeric(file.info(ruta)$size))
stopifnot(length(mida) == 1L, !is.na(mida), mida > 0)

capcalera <- readLines(ruta, n = 1L, warn = FALSE, encoding = "latin1")
capcalera <- sub("^\ufeff", "", capcalera)
stopifnot(
  length(capcalera) == 1L,
  identical(trimws(capcalera),
            "Provincias;Grupos ECOICOP ver.2;Tipo de dato;Periodo;Total")
)

md5_actual <- unname(as.character(tools::md5sum(ruta)))
stopifnot(length(md5_actual) == 1L, grepl("^[a-f0-9]{32}$", md5_actual))

# 3. Crear el registre o llegir el ja existent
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
  registre <- data.frame(
    id_font = "F017",
    taula_ine = "76154",
    fitxer = nom,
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
  identical(registre$id_font, "F017"),
  identical(registre$taula_ine, "76154"),
  identical(registre$fitxer, nom),
  identical(registre$url, url),
  identical(registre$ruta_local, ruta),
  identical(tolower(registre$md5), tolower(md5_actual))
)

# 5. Desar només si el registre encara no existeix
if (!file.exists(sortida)) {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
} else {
  cat("Registre existent: integritat verificada, sense modificacions.\n")
}

# 6. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F017\n")
print(data.frame(
  taula_ine = "76154",
  fitxer = nom,
  mida_KB = round(mida / 1024, 1),
  md5 = md5_actual
), row.names = FALSE)
cat("Original registrat: 1 de 1\n")
cat("Registre:", sortida, "\n")
cat("Original modificat: NO\n")
cat("Cobertura temporal, territorial i índex general pendents de DAT-02.2.\n")
cat("Validació de procedència completada correctament.\n")

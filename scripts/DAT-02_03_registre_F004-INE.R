# ==========================================
# DAT-02.3 - Registre de procedència de F004-INE
# Font: INE - Població per sexe i país de naixement (taula 66386)
# Període: 2021-2025 (cobertura pendent de DAT-02.2)
# ==========================================

# 1. Identificar l'original i la font oficial
carpeta <- "dades/originals/F004-INE"
nom <- "66386.csv"
ruta <- file.path(carpeta, nom)
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/66386.csv"
sortida <- "metadades/registre_procedencia_F004-INE.csv"
columnes <- c("id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5")

# 2. Comprovar l'original, sense modificar-lo
stopifnot(file.exists(ruta))
mida <- unname(as.numeric(file.info(ruta)$size))
stopifnot(length(mida) == 1L, !is.na(mida), mida > 0)
capcalera <- readLines(ruta, n = 1L, warn = FALSE, encoding = "UTF-8")
capcalera <- sub("^\ufeff", "", capcalera) # Retirar BOM si hi és
stopifnot(
  length(capcalera) == 1L,
  identical(trimws(capcalera),
            "Provincias;Municipios;Secciones;Sexo;País de nacimiento;Periodo;Total")
)
md5_actual <- unname(as.character(tools::md5sum(ruta)))
stopifnot(length(md5_actual) == 1L, grepl("^[a-f0-9]{32}$", md5_actual))

# 3. Crear el registre o llegir-ne la versió existent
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
    id_font = "F004-INE",
    taula_ine = "66386",
    fitxer = nom,
    url = url,
    ruta_local = ruta,
    md5 = md5_actual,
    stringsAsFactors = FALSE
  )
}

# 4. Validar procedència i integritat (sense reescriptures)
stopifnot(
  identical(names(registre), columnes),
  nrow(registre) == 1L,
  identical(registre$id_font, "F004-INE"),
  identical(registre$taula_ine, "66386"),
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

# 6. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F004-INE\n")
print(data.frame(
  taula_ine = "66386",
  fitxer = nom,
  mida_MB = round(mida / 1024^2, 2),
  md5 = md5_actual
), row.names = FALSE)
cat("Original registrat: 1 de 1\n")
cat("Registre:", sortida, "\n")
cat("Original modificat: NO\n")
cat("Cobertura temporal i territorial pendents de DAT-02.2.\n")
cat("Validació de procedència completada correctament.\n")

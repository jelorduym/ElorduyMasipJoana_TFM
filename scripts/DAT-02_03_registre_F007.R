# ==========================================
# DAT-02.3 - Registre de procedència de F007
# Font: Portal de Dades de Barcelona (exportació ZIP manual)
# Període del TFM: 2015-2025
# ==========================================

carpeta <- "dades/originals/F007"
sortida <- "metadades/registre_procedencia_F007.csv"
fitxers_zip <- list.files(carpeta, pattern = "\\.zip$", full.names = TRUE,
                          ignore.case = TRUE)
stopifnot(length(fitxers_zip) == 1L)
ruta_zip <- fitxers_zip[[1]]

# 1. Verificar original i preparar extracció temporal (no persistent)
stopifnot(file.exists(ruta_zip), file.info(ruta_zip)$size > 0)
stopifnot(setequal(utils::unzip(ruta_zip, list = TRUE)$Name,
                   c("Metadata.txt", "Taula estadistica.csv")))

llegeix_zip <- function(ruta_zip) {
  temporal <- tempfile(pattern = "F007_registre_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  utils::unzip(ruta_zip, exdir = temporal)

  csv <- file.path(temporal, "Taula estadistica.csv")
  txt <- file.path(temporal, "Metadata.txt")
  stopifnot(file.exists(csv), file.exists(txt))

  metadades <- readLines(txt, warn = FALSE, encoding = "latin1")
  extreu <- function(prefix) {
    linia <- grep(paste0("^", prefix), metadades, value = TRUE)
    stopifnot(length(linia) == 1L)
    trimws(sub("^[^:]+:", "", linia))
  }

  list(
    url = extreu("Enllac de l'aplicacio"),
    titol = extreu("Titol"),
    unitat = extreu("Unitat"),
    data_publicacio = extreu("Data de publicacio"),
    llicencia = extreu("Llicencia"),
    md5_csv = unname(as.character(tools::md5sum(csv))),
    md5_metadades = unname(as.character(tools::md5sum(txt)))
  )
}

meta <- llegeix_zip(ruta_zip)
stopifnot(
  grepl("ztp8tiks8r", meta$url, fixed = TRUE),
  grepl("emigrants", meta$titol, ignore.case = TRUE)
)
md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))

# 2. Construir registre del ZIP i dels seus continguts
registre <- data.frame(
  id_font = "F007",
  fitxer = basename(ruta_zip),
  url = meta$url,
  ruta_local = ruta_zip,
  md5 = md5_zip,
  fitxer_csv_intern = "Taula estadistica.csv",
  md5_csv = meta$md5_csv,
  fitxer_metadades_intern = "Metadata.txt",
  md5_metadades = meta$md5_metadades,
  titol = meta$titol,
  unitat = meta$unitat,
  data_publicacio_metadades = meta$data_publicacio,
  llicencia = meta$llicencia,
  cobertura_export = "1997-2025",
  periode_tfm = "2015-2025",
  via_adquisicio = "Exportacio ZIP manual; sense API",
  stringsAsFactors = FALSE
)
stopifnot(
  grepl("^https://", registre$url),
  all(grepl("^[a-f0-9]{32}$", c(
    registre$md5, registre$md5_csv, registre$md5_metadades
  )))
)

# 3. Escriure només si no existeix, o comprovar que és idèntic
if (file.exists(sortida)) {
  existent <- read.csv(sortida, colClasses = "character",
                       fileEncoding = "UTF-8-BOM", check.names = FALSE)
  stopifnot(
    identical(names(existent), names(registre)),
    nrow(existent) == 1L,
    all(vapply(names(registre), function(nom) {
      identical(existent[[nom]], registre[[nom]])
    }, logical(1)))
  )
  cat("Registre existent: integritat verificada, sense modificacions.\n")
} else {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
}

# 4. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F007\n")
cat("Originals conservats: 1 ZIP amb 2 fitxers interns\n")
cat("Període de l'exportació: 1997-2025\n")
cat("Període del TFM: 2015-2025\n")
cat("MD5 verificats: ZIP, CSV intern i metadades\n")
cat("Registre:", sortida, "\n")
cat("Validació de procedència completada correctament.\n")

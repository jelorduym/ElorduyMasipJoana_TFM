# ============================================================================
# DAT-02.3 - Registre de procedencia de F013
# F013 - Pes de l'atur (Portal Barcelona Dades, Ajuntament de Barcelona)
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/av935yrhx9
# Periode del TFM: 2015-2025 (dades mensuals)
# ============================================================================

# 1. Localitzar l'original conservat
stopifnot(dir.exists("scripts"), dir.exists("metadades"))

carpeta <- "dades/originals/F013"
sortida <- "metadades/registre_procedencia_F013.csv"
fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)
if (length(fitxers_zip) != 1L) {
  stop("F013: cal exactament un ZIP a dades/originals/F013/. Executa DAT-02.1.")
}
ruta_zip <- fitxers_zip[[1L]]
mida_zip <- as.numeric(file.info(ruta_zip)$size)
if (is.na(mida_zip) || mida_zip <= 0) {
  stop("F013: l'original ZIP no existeix o es buit.")
}
md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))

# 2. Verificar contingut intern i metadades
verificar_original_F013 <- function(ruta) {
  membres <- c("Metadata.txt", "Taula estadistica.csv")
  index <- utils::unzip(ruta, list = TRUE)$Name
  if (length(index) != 2L || !setequal(index, membres)) {
    stop("F013: el ZIP no conte exactament Metadata.txt i Taula estadistica.csv.")
  }

  carpeta_tmp <- tempfile(pattern = "F013_registre_")
  dir.create(carpeta_tmp)
  on.exit(unlink(carpeta_tmp, recursive = TRUE), add = TRUE)
  utils::unzip(ruta, files = membres, exdir = carpeta_tmp)

  ruta_meta <- file.path(carpeta_tmp, "Metadata.txt")
  ruta_csv <- file.path(carpeta_tmp, "Taula estadistica.csv")
  if (!all(file.exists(c(ruta_meta, ruta_csv)))) {
    stop("F013: no s'han pogut llegir els dos fitxers interns.")
  }
  md5_interns <- unname(as.character(tools::md5sum(c(ruta_csv, ruta_meta))))

  meta_bytes <- readLines(ruta_meta, warn = FALSE, encoding = "bytes")
  meta <- iconv(meta_bytes, from = "CP1252", to = "UTF-8", sub = NA)
  if (anyNA(meta)) {
    stop("F013: no es pot interpretar Metadata.txt amb codificacio CP1252.")
  }
  extreu <- function(prefix) {
    coincidencies <- grep(paste0("^", prefix, "[[:space:]]*:"), meta,
                          value = TRUE)
    if (length(coincidencies) != 1L) {
      stop(sprintf("F013: falta o es duplica el camp '%s' de Metadata.txt.",
                   prefix))
    }
    trimws(sub("^[^:]+:", "", coincidencies[[1L]]))
  }

  url <- extreu("Enllac de l'aplicacio")
  titol <- extreu("Titol")
  unitat <- extreu("Unitat")
  data_publicacio <- extreu("Data de publicacio")
  llicencia <- extreu("Llicencia")
  if (!grepl("av935yrhx9", url, fixed = TRUE) ||
      !grepl("^https://", url) ||
      !grepl("Pes de l", titol, fixed = TRUE) ||
      !identical(unitat, "Taxa") ||
      !identical(llicencia, "CC BY 4.0")) {
    stop("F013: les metadades no corresponen a la font esperada.")
  }

  # L'exportacio CSV utilitza ';' i codificacio Windows-1252.
  capcalera_bytes <- readLines(ruta_csv, n = 1L, warn = FALSE,
                               encoding = "bytes")
  capcalera <- iconv(capcalera_bytes, from = "CP1252", to = "UTF-8",
                     sub = NA)
  if (length(capcalera) != 1L || is.na(capcalera)) {
    stop("F013: no es pot llegir la capcalera CSV en CP1252.")
  }
  columnes <- strsplit(capcalera, ";", fixed = TRUE)[[1L]]
  if (length(columnes) < 134L || columnes[[1L]] != "Territori" ||
      anyDuplicated(columnes) > 0L) {
    stop("F013: capcalera CSV inesperada o mesos duplicats.")
  }
  mesos <- columnes[-1L]
  if (!all(grepl("20[0-9]{2}$", mesos))) {
    stop("F013: no es pot identificar l'any de totes les columnes mensuals.")
  }
  anys <- as.integer(sub(".*(20[0-9]{2})$", "\\1", mesos))
  mesos_per_any <- table(anys)
  if (!all(vapply(2015:2025, function(any) {
    sum(anys == any) == 12L
  }, logical(1)))) {
    stop("F013: no hi ha 12 columnes mensuals per any de 2015 a 2025.")
  }

  list(
    url = url, titol = titol, unitat = unitat,
    data_publicacio = data_publicacio, llicencia = llicencia,
    md5_csv = md5_interns[[1L]], md5_metadades = md5_interns[[2L]],
    mesos_exportats = length(mesos),
    primer_any = min(anys), darrer_any = max(anys),
    mesos_tfm = sum(anys %in% 2015:2025)
  )
}

meta <- verificar_original_F013(ruta_zip)
md5_verificats <- c(md5_zip, meta$md5_csv, meta$md5_metadades)
if (anyNA(md5_verificats) ||
    !all(grepl("^[a-fA-F0-9]{32}$", md5_verificats))) {
  stop("F013: error en calcular els MD5 de l'original o els fitxers interns.")
}

# 3. Construir el registre de procedencia
registre <- data.frame(
  id_font = "F013",
  fitxer = basename(ruta_zip),
  url = meta$url,
  ruta_local = ruta_zip,
  mida_bytes = as.character(mida_zip),
  md5 = md5_zip,
  fitxer_csv_intern = "Taula estadistica.csv",
  md5_csv = meta$md5_csv,
  fitxer_metadades_intern = "Metadata.txt",
  md5_metadades = meta$md5_metadades,
  titol = meta$titol,
  unitat = meta$unitat,
  data_publicacio_metadades = meta$data_publicacio,
  llicencia = meta$llicencia,
  cobertura_export = paste0(meta$primer_any, "-", meta$darrer_any),
  periode_tfm = "2015-2025",
  periodicitat = "Mensual",
  mesos_exportats = as.character(meta$mesos_exportats),
  mesos_tfm = as.character(meta$mesos_tfm),
  via_adquisicio = "Exportacio ZIP manual del Portal Barcelona Dades",
  stringsAsFactors = FALSE
)
stopifnot(nrow(registre) == 1L, meta$mesos_tfm == 132L)

# 4. Escriure nomes si no existeix; altrament, verificar identitat
if (file.exists(sortida)) {
  existent <- utils::read.csv(
    sortida, colClasses = "character", fileEncoding = "UTF-8-BOM",
    check.names = FALSE, stringsAsFactors = FALSE
  )
  rownames(existent) <- NULL
  if (!identical(existent, registre)) {
    stop(paste(
      "El registre F013 ja existeix pero no coincideix amb l'original",
      "o les metadades actuals. Revisa'l; no se sobreescriu."
    ))
  }
  cat("Registre existent: verificat sense modificacions.\n")
} else {
  utils::write.csv(registre, sortida, row.names = FALSE,
                   fileEncoding = "UTF-8")
  escrit <- utils::read.csv(
    sortida, colClasses = "character", fileEncoding = "UTF-8-BOM",
    check.names = FALSE, stringsAsFactors = FALSE
  )
  rownames(escrit) <- NULL
  stopifnot(identical(escrit, registre))
  cat("Registre de procedencia creat.\n")
}

# 5. Resum de les comprovacions
cat("\nDAT-02.3 - REGISTRE DE PROCEDENCIA F013\n")
cat("Original conservat: 1 ZIP amb 2 fitxers interns\n")
cat("Periode de l'exportacio:", registre$cobertura_export, "\n")
cat("Mesos exportats:", meta$mesos_exportats, "\n")
cat("Periode del TFM: 2015-2025 (", meta$mesos_tfm,
    " mesos)\n", sep = "")
cat("MD5 verificats: ZIP, CSV intern i Metadata.txt (3 de 3)\n")
cat("Registre:", sortida, "\n")
cat("Original modificat: NO\n")
cat("Validacio de procedencia completada correctament.\n")

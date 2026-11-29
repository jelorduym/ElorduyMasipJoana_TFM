# ============================================================================
# DAT-02.3 - Registre de procedencia de F013-ALT
# F013-ALT - Nombre de persones registrades a l'atur per sexe
# Font: Portal Barcelona Dades (Ajuntament de Barcelona)
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl
# Periode del TFM: 2015-2025 (132 mesos)
# ============================================================================

# 1. Localitzar l'original conservat
stopifnot(dir.exists("scripts"), dir.exists("metadades"))

carpeta <- "dades/originals/F013-ALT"
sortida <- "metadades/registre_procedencia_F013-ALT.csv"
stopifnot(dir.exists(carpeta))

fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)
if (length(fitxers_zip) != 1L) {
  stop("F013-ALT: cal exactament un ZIP original a dades/originals/F013-ALT/.")
}
ruta_zip <- fitxers_zip[[1L]]
mida_zip <- as.numeric(file.info(ruta_zip)$size)
if (is.na(mida_zip) || mida_zip <= 0) {
  stop("F013-ALT: l'original ZIP no existeix o es buit.")
}
md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))

# Empremta de la copia original verificada en DAT-02.1
# Si el portal publica una altra versio, cal revisar-la abans de registrar-la
md5_zip_esperat <- "ae0f84019c9bab221d5c7ee6ddc7e512"
if (!identical(tolower(md5_zip), md5_zip_esperat)) {
  stop("F013-ALT: el MD5 del ZIP no coincideix amb l'original de DAT-02.1.")
}

# 2. Verificar els dos membres del ZIP
membres <- c("Metadata.txt", "Taula estadistica.csv")
index <- utils::unzip(ruta_zip, list = TRUE)$Name
if (length(index) != 2L || !setequal(index, membres)) {
  stop("F013-ALT: el ZIP ha de contenir nomes Metadata.txt i Taula estadistica.csv.")
}

tmp <- tempfile(pattern = "F013_ALT_registre_")
dir.create(tmp)
on.exit_registre <- function() unlink(tmp, recursive = TRUE)
# La carpeta temporal s'elimina al final de l'script (o despres d'un error)

resultat <- tryCatch({
  utils::unzip(ruta_zip, files = membres, exdir = tmp)
  ruta_meta <- file.path(tmp, "Metadata.txt")
  ruta_csv <- file.path(tmp, "Taula estadistica.csv")
  if (!all(file.exists(c(ruta_meta, ruta_csv)))) {
    stop("F013-ALT: no s'han pogut extreure els dos fitxers interns.")
  }
  md5_interns <- unname(as.character(tools::md5sum(c(ruta_csv, ruta_meta))))
  names(md5_interns) <- c("csv", "metadades")

  # Els dos membres estan codificats en Windows-1252
  meta_bytes <- readLines(ruta_meta, warn = FALSE, encoding = "bytes")
  meta <- iconv(meta_bytes, from = "CP1252", to = "UTF-8", sub = NA)
  if (anyNA(meta)) {
    stop("F013-ALT: Metadata.txt no es pot llegir en Windows-1252.")
  }
  extreu <- function(camp) {
    patro <- paste0("^", camp, "[[:space:]]*:")
    linies <- grep(patro, meta, value = TRUE)
    if (length(linies) != 1L) {
      stop(sprintf("F013-ALT: camp de metadades absent o duplicat: %s", camp))
    }
    trimws(sub("^[^:]+:", "", linies[[1L]]))
  }

  url <- extreu("Enllac de l'aplicacio")
  titol <- extreu("Titol")
  unitat <- extreu("Unitat")
  publicacio <- extreu("Data de publicacio")
  llicencia <- extreu("Llicencia")
  if (!identical(url,
                 "https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl") ||
      !identical(titol, "Nombre de persones registrades a l'atur per sexe") ||
      !identical(unitat, "Nombre") ||
      !identical(llicencia, "CC BY 4.0") ||
      !nzchar(publicacio)) {
    stop("F013-ALT: les metadades no corresponen a la font esperada.")
  }

  taula <- utils::read.table(
    ruta_csv, header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", check.names = FALSE,
    colClasses = "character", stringsAsFactors = FALSE,
    fileEncoding = "CP1252"
  )
  if (nrow(taula) != 172L || ncol(taula) != 156L ||
      !identical(names(taula)[1:2], c("Territori", "Sexe")) ||
      anyDuplicated(names(taula)) > 0L ||
      anyDuplicated(taula[, c("Territori", "Sexe")]) > 0L ||
      !setequal(unique(taula$Sexe), c("Dona", "Home")) ||
      anyNA(taula[, 1:2])) {
    stop("F013-ALT: estructura del CSV o claus territorials inesperades.")
  }
  territoris <- unique(taula$Territori)
  especials <- c("No consta (Districte)", "No consta (Barri)")
  if (length(territoris) != 86L ||
      !all(c("Barcelona", especials, "Sant Andreu (Districte)",
             "Sant Andreu (Barri)") %in% territoris) ||
      !all(table(taula$Territori) == 2L)) {
    stop("F013-ALT: cobertura territorial o desagregacio per sexe inesperades.")
  }

  columnes_mensuals <- names(taula)[-(1:2)]
  if (!all(grepl("20[0-9]{2}$", columnes_mensuals))) {
    stop("F013-ALT: no es poden reconeixer els anys de les columnes mensuals.")
  }
  anys <- as.integer(sub(".*(20[0-9]{2})$", "\\1", columnes_mensuals))
  if (!identical(range(anys), c(2014L, 2026L)) ||
      !all(vapply(2015:2025, function(any) sum(anys == any) == 12L,
                  logical(1)))) {
    stop("F013-ALT: la cobertura mensual de 2015-2025 es incompleta.")
  }
  index_tfm <- which(anys %in% 2015:2025) + 2L
  valors <- trimws(as.vector(as.matrix(taula[, index_tfm, drop = FALSE])))
  numerics <- grepl("^[0-9]+(,[0-9]+)?$", valors)
  if (length(valors) != 22704L || !all(numerics | valors == "-")) {
    stop("F013-ALT: recompte o representacio inesperada dels valors 2015-2025.")
  }

  list(
    url = url, titol = titol, unitat = unitat,
    data_publicacio = publicacio, llicencia = llicencia,
    md5_csv = md5_interns[["csv"]],
    md5_metadades = md5_interns[["metadades"]],
    mesos_exportats = length(anys),
    primer_any = min(anys), darrer_any = max(anys),
    mesos_tfm = length(index_tfm), territoris = length(territoris),
    sexes = paste(sort(unique(taula$Sexe)), collapse = "; ")
  )
}, finally = on.exit_registre())

# 3. Verificar MD5 i construir el registre
md5_verificats <- c(md5_zip, resultat$md5_csv, resultat$md5_metadades)
if (anyNA(md5_verificats) ||
    !all(grepl("^[a-fA-F0-9]{32}$", md5_verificats))) {
  stop("F013-ALT: no s'han pogut calcular els tres MD5 correctament.")
}

registre <- data.frame(
  id_font = "F013-ALT",
  fitxer = basename(ruta_zip),
  url = resultat$url,
  ruta_local = ruta_zip,
  mida_bytes = as.character(mida_zip),
  md5 = md5_zip,
  fitxer_csv_intern = "Taula estadistica.csv",
  md5_csv = resultat$md5_csv,
  fitxer_metadades_intern = "Metadata.txt",
  md5_metadades = resultat$md5_metadades,
  titol = resultat$titol,
  unitat = resultat$unitat,
  data_publicacio_metadades = resultat$data_publicacio,
  llicencia = resultat$llicencia,
  cobertura_export = paste0(resultat$primer_any, "-", resultat$darrer_any),
  periode_tfm = "2015-2025",
  periodicitat = "Mensual",
  mesos_exportats = as.character(resultat$mesos_exportats),
  mesos_tfm = as.character(resultat$mesos_tfm),
  via_adquisicio = "Exportacio ZIP manual del Portal Barcelona Dades",
  stringsAsFactors = FALSE
)
stopifnot(nrow(registre) == 1L, resultat$mesos_tfm == 132L)

# 4. Crear o comprovar el registre sense sobreescriure'l
llegir_registre <- function(ruta) {
  dades <- utils::read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    check.names = FALSE, stringsAsFactors = FALSE
  )
  rownames(dades) <- NULL
  dades
}
if (file.exists(sortida)) {
  if (!identical(llegir_registre(sortida), registre)) {
    stop("F013-ALT: el registre existent es diferent; no se sobreescriu.")
  }
  cat("Registre existent: verificat sense modificacions.\n")
} else {
  utils::write.csv(registre, sortida, row.names = FALSE,
                   fileEncoding = "UTF-8")
  stopifnot(identical(llegir_registre(sortida), registre))
  cat("Registre de procedencia creat.\n")
}

# 5. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDENCIA F013-ALT\n")
cat("Original conservat: 1 ZIP amb 2 fitxers interns\n")
cat("Periode de l'exportacio:", registre$cobertura_export, "\n")
cat("Mesos exportats:", resultat$mesos_exportats, "\n")
cat("Periode del TFM: 2015-2025 (", resultat$mesos_tfm,
    " mesos)\n", sep = "")
cat("Territoris:", resultat$territoris, "; sexes:", resultat$sexes, "\n")
cat("MD5 verificats: ZIP, CSV intern i Metadata.txt (3 de 3)\n")
cat("Registre:", sortida, "\n")
cat("Original modificat: NO\n")
cat("Validacio de procedencia completada correctament.\n")

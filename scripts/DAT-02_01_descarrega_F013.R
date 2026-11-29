# ==========================================
# DAT-02.1 - Adquisicio i verificacio de F013
# Font: Portal Barcelona Dades - Pes de l'atur
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/av935yrhx9
# Periode del TFM: 2015-2025 (dades mensuals)
# Adquisicio: exportacio manual ZIP; conservar el fitxer original
# ==========================================

carpeta <- "dades/originals/F013"
ruta_registre <- "metadades/registre_procedencia_F013.csv"
membres_esperats <- c("Metadata.txt", "Taula estadistica.csv")
id_taula <- "av935yrhx9"

# 1. Comprovar l'arrel del projecte
stopifnot(dir.exists("scripts"), dir.exists("metadades"))
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. Funcio de verificacio d'un ZIP de F013
verificar_zip_F013 <- function(ruta) {
  stopifnot(file.exists(ruta), grepl("\\.zip$", ruta, ignore.case = TRUE))
  stopifnot(!is.na(file.info(ruta)$size), file.info(ruta)$size > 0)

  contingut <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(setequal(contingut, membres_esperats),
            length(contingut) == length(membres_esperats))

  # El ZIP original utilitza codificacio Windows-1252
  llegir_membre <- function(nom) {
    connexio <- unz(ruta, nom, open = "r")
    linies <- tryCatch(
      readLines(connexio, warn = FALSE),
      finally = close(connexio)
    )
    text_utf8 <- iconv(linies, from = "CP1252", to = "UTF-8", sub = NA)
    stopifnot(!anyNA(text_utf8))
    text_utf8
  }

  metadata <- llegir_membre("Metadata.txt")
  stopifnot(
    any(grepl(id_taula, metadata, fixed = TRUE)),
    any(grepl("Pes de l", metadata, fixed = TRUE)),
    any(grepl("Unitat: Taxa", metadata, fixed = TRUE))
  )

  linies_csv <- llegir_membre("Taula estadistica.csv")
  stopifnot(length(linies_csv) == 85L)

  taula <- utils::read.table(
    text = paste(linies_csv, collapse = "\n"),
    header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", check.names = FALSE,
    colClasses = "character", stringsAsFactors = FALSE,
    fill = FALSE
  )

  stopifnot(
    nrow(taula) == 84L,
    ncol(taula) > 133L,
    identical(names(taula)[[1L]], "Territori"),
    !anyNA(taula$Territori),
    all(nzchar(trimws(taula$Territori))),
    !anyDuplicated(taula$Territori),
    identical(taula$Territori[[1L]], "Barcelona")
  )

  # Diferenciar explicitament ciutat, districtes i barris
  districtes <- c(
    "Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
    "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó",
    "Nou Barris", "Sant Andreu (Districte)", "Sant Martí"
  )
  stopifnot(
    all(districtes %in% taula$Territori),
    "Sant Andreu (Barri)" %in% taula$Territori,
    sum(taula$Territori %in% districtes) == 10L,
    nrow(taula) - 1L - length(districtes) == 73L
  )

  capcaleres <- names(taula)[-1L]
  stopifnot(all(grepl("20[0-9]{2}$", capcaleres)))
  anys <- as.integer(sub(".*(20[0-9]{2})$", "\\1", capcaleres))
  anys_tfm <- 2015:2025
  mesos_per_any <- vapply(
    anys_tfm, function(any) sum(anys == any), integer(1)
  )
  stopifnot(all(mesos_per_any == 12L))

  index_tfm <- which(anys %in% anys_tfm) + 1L
  valors <- as.vector(as.matrix(taula[, index_tfm, drop = FALSE]))
  valors_num <- suppressWarnings(as.numeric(
    gsub(",", ".", trimws(valors), fixed = TRUE)
  ))
  stopifnot(
    length(valors_num) == 84L * 12L * length(anys_tfm),
    !anyNA(valors_num),
    all(is.finite(valors_num))
  )

  list(
    contingut = contingut,
    anys = anys,
    territoris = nrow(taula),
    districtes = length(districtes),
    barris = nrow(taula) - 1L - length(districtes),
    mesos_tfm = length(index_tfm),
    valors_tfm = length(valors_num),
    zeros_tfm = sum(valors_num == 0),
    negatius_tfm = sum(valors_num < 0)
  )
}

# 3. Conservar el ZIP original. Si ja hi es, evitar una nova seleccio
fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)

if (length(fitxers_zip) == 0L) {
  cat("Selecciona el ZIP original de F013 descarregat del portal.\n")
  origen <- file.choose()
  comprovacio_origen <- verificar_zip_F013(origen)
  ruta_zip <- file.path(carpeta, basename(origen))
  stopifnot(!file.exists(ruta_zip))
  stopifnot(isTRUE(file.copy(origen, ruta_zip, overwrite = FALSE)))
  stopifnot(identical(
    unname(as.character(tools::md5sum(origen))),
    unname(as.character(tools::md5sum(ruta_zip)))
  ))
} else {
  if (length(fitxers_zip) != 1L) {
    stop("Hi ha mes d'un ZIP a dades/originals/F013; cal revisar-ho.")
  }
  ruta_zip <- fitxers_zip[[1L]]
}

# 4. Verificar novament el fitxer conservat
resultat <- verificar_zip_F013(ruta_zip)
md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(grepl("^[a-fA-F0-9]{32}$", md5_zip))

# 5. Si hi ha un registre de procedencia previ, comprovar el MD5
if (file.exists(ruta_registre)) {
  registre <- utils::read.csv(
    ruta_registre, colClasses = "character",
    fileEncoding = "UTF-8-BOM", check.names = FALSE
  )
  stopifnot(
    nrow(registre) == 1L,
    "md5" %in% names(registre),
    identical(registre$md5[[1L]], md5_zip)
  )
}

# 6. Resum de l'adquisicio
cat("\nDAT-02.1 - ADQUISICIO F013\n")
cat("ZIP conservat:", ruta_zip, "\n")
cat("Mida ZIP (KB):", round(file.info(ruta_zip)$size / 1024, 1), "\n")
cat("Contingut:", paste(resultat$contingut, collapse = "; "), "\n")
cat("Anys exportats:", min(resultat$anys), "-", max(resultat$anys), "\n")
cat("Mesos exportats:", length(resultat$anys), "\n")
cat("Cobertura 2015-2025: 12 mesos per any, completa\n")
cat("Territoris:", resultat$territoris,
    "(ciutat: 1; districtes:", resultat$districtes,
    "; barris:", resultat$barris, ")\n")
cat("Observacions del TFM:", resultat$valors_tfm, "\n")
cat("Zeros al periode del TFM:", resultat$zeros_tfm, "\n")
cat("Negatius al periode del TFM:", resultat$negatius_tfm, "\n")
cat("MD5 ZIP:", md5_zip, "\n")
cat("Registre de procedencia:", if (file.exists(ruta_registre))
  "MD5 coincident" else "pendent de DAT-02.3", "\n")
cat("Original conservat; control de qualitat definitiu pendent de DAT-02.2.\n")

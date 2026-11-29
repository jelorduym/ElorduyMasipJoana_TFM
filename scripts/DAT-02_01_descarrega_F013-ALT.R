# ==========================================
# DAT-02.1 - Adquisicio i verificacio de F013-ALT
# Font: Portal Barcelona Dades - Nombre de persones registrades a l'atur per sexe
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl
# Periode del TFM: 2015-2025 (dades mensuals)
# Adquisicio: exportacio manual ZIP; conservar l'original sense canvis
# ==========================================

carpeta <- "dades/originals/F013-ALT"
ruta_registre <- "metadades/registre_procedencia_F013-ALT.csv"
membres_esperats <- c("Metadata.txt", "Taula estadistica.csv")
id_taula <- "f4zfy4mdvl"
anys_tfm <- 2015:2025

# 1. Comprovar l'arrel del projecte
stopifnot(dir.exists("scripts"), dir.exists("metadades"))
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. Verificar l'estructura i el contingut de l'exportacio
verificar_zip_F013_ALT <- function(ruta) {
  stopifnot(file.exists(ruta), grepl("\\.zip$", ruta, ignore.case = TRUE))
  stopifnot(!is.na(file.info(ruta)$size), file.info(ruta)$size > 0)

  contingut <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(length(contingut) == length(membres_esperats),
            setequal(contingut, membres_esperats))

  # El CSV del ZIP original esta codificat en Windows-1252
  llegir_membre <- function(nom) {
    connexio <- unz(ruta, nom, open = "r")
    linies <- tryCatch(
      readLines(connexio, warn = FALSE),
      finally = close(connexio)
    )
    linies_utf8 <- iconv(linies, from = "CP1252", to = "UTF-8", sub = NA)
    stopifnot(!anyNA(linies_utf8))
    linies_utf8
  }

  metadata <- llegir_membre("Metadata.txt")
  stopifnot(
    any(grepl(id_taula, metadata, fixed = TRUE)),
    any(grepl("Nombre de persones registrades a l'atur per sexe",
              metadata, fixed = TRUE)),
    any(grepl("Unitat: Nombre", metadata, fixed = TRUE)),
    any(grepl("CC BY 4.0", metadata, fixed = TRUE))
  )

  linies_csv <- llegir_membre("Taula estadistica.csv")
  taula <- utils::read.table(
    text = paste(linies_csv, collapse = "\n"),
    header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", check.names = FALSE,
    colClasses = "character", stringsAsFactors = FALSE,
    fill = FALSE
  )

  stopifnot(
    nrow(taula) == 172L,
    ncol(taula) == 156L,
    identical(names(taula)[1:2], c("Territori", "Sexe")),
    !anyNA(taula[, 1:2]),
    all(nzchar(trimws(taula$Territori))),
    all(nzchar(trimws(taula$Sexe))),
    setequal(unique(taula$Sexe), c("Dona", "Home")),
    !anyDuplicated(taula[, c("Territori", "Sexe")])
  )

  territoris <- unique(taula$Territori)
  districtes <- c(
    "Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
    "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó",
    "Nou Barris", "Sant Andreu (Districte)", "Sant Martí"
  )
  especials <- c("No consta (Districte)", "No consta (Barri)")
  barris <- setdiff(territoris, c("Barcelona", districtes, especials))
  stopifnot(
    length(territoris) == 86L,
    "Barcelona" %in% territoris,
    all(districtes %in% territoris),
    "Sant Andreu (Barri)" %in% barris,
    all(especials %in% territoris),
    length(barris) == 73L,
    all(table(taula$Territori) == 2L)
  )

  capcaleres <- names(taula)[-(1:2)]
  stopifnot(all(grepl("20[0-9]{2}$", capcaleres)))
  anys <- as.integer(sub(".*(20[0-9]{2})$", "\\1", capcaleres))
  mesos_per_any <- vapply(
    anys_tfm, function(any) sum(anys == any), integer(1)
  )
  stopifnot(all(mesos_per_any == 12L))

  index_tfm <- which(anys %in% anys_tfm) + 2L
  valors <- trimws(as.vector(as.matrix(taula[, index_tfm, drop = FALSE])))
  patr_num <- "^[0-9]+(,[0-9]+)?$"
  es_numeric <- grepl(patr_num, valors)
  es_guio <- valors == "-"
  stopifnot(
    length(valors) == 86L * 2L * 12L * length(anys_tfm),
    all(es_numeric | es_guio)
  )

  valors_num <- as.numeric(gsub(",", ".", valors[es_numeric], fixed = TRUE))
  stopifnot(!anyNA(valors_num), all(is.finite(valors_num)))

  # No atribuir un significat oficial al guio ni arrodonir els decimals
  # Les dues categories 'No consta' es conserven en aquesta fase
  list(
    contingut = contingut,
    anys = anys,
    territoris = length(territoris),
    districtes = length(districtes),
    barris = length(barris),
    especials = especials,
    sexes = unique(taula$Sexe),
    mesos_tfm = length(index_tfm),
    observacions_tfm = length(valors),
    numerics_tfm = sum(es_numeric),
    guions_tfm = sum(es_guio),
    decimals_no_enters = sum(valors_num != trunc(valors_num)),
    zeros_tfm = sum(valors_num == 0),
    negatius_tfm = sum(valors_num < 0)
  )
}

# 3. Incorporar l'original sense sobreescriptures silencioses
fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)

if (length(fitxers_zip) == 0L) {
  cat("Selecciona el ZIP original de F013-ALT descarregat del portal.\n")
  origen <- file.choose()
  verificar_zip_F013_ALT(origen)
  ruta_zip <- file.path(carpeta, basename(origen))
  stopifnot(!file.exists(ruta_zip))
  stopifnot(isTRUE(file.copy(origen, ruta_zip, overwrite = FALSE)))
  stopifnot(identical(
    unname(as.character(tools::md5sum(origen))),
    unname(as.character(tools::md5sum(ruta_zip)))
  ))
} else {
  if (length(fitxers_zip) != 1L) {
    stop("Hi ha mes d'un ZIP a F013-ALT; revisa els originals.")
  }
  ruta_zip <- fitxers_zip[[1L]]
}

# 4. Comprovar de nou el fitxer conservat i calcular-ne el MD5
resultat <- verificar_zip_F013_ALT(ruta_zip)
md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(grepl("^[a-fA-F0-9]{32}$", md5_zip))

# 5. Si ja hi ha registre, exigir que el MD5 sigui coincident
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
cat("\nDAT-02.1 - ADQUISICIO F013-ALT\n")
cat("ZIP conservat:", ruta_zip, "\n")
cat("Mida ZIP (KB):", round(file.info(ruta_zip)$size / 1024, 1), "\n")
cat("Contingut:", paste(resultat$contingut, collapse = "; "), "\n")
cat("Anys exportats:", min(resultat$anys), "-", max(resultat$anys), "\n")
cat("Mesos exportats:", length(resultat$anys), "\n")
cat("Cobertura 2015-2025: 12 mesos per any, completa\n")
cat("Territoris:", resultat$territoris,
    "(ciutat: 1; districtes:", resultat$districtes,
    "; barris:", resultat$barris,
    "; especials:", length(resultat$especials), ")\n")
cat("Sexes:", paste(resultat$sexes, collapse = "; "), "\n")
cat("Observacions del TFM:", resultat$observacions_tfm, "\n")
cat("Numerics al periode del TFM:", resultat$numerics_tfm, "\n")
cat("Guions '-' al periode del TFM:", resultat$guions_tfm, "\n")
cat("Numerics amb part decimal no nul·la:", resultat$decimals_no_enters, "\n")
cat("Zeros al periode del TFM:", resultat$zeros_tfm, "\n")
cat("Negatius al periode del TFM:", resultat$negatius_tfm, "\n")
cat("MD5 ZIP:", md5_zip, "\n")
cat("Registre de procedencia:", if (file.exists(ruta_registre))
  "MD5 coincident" else "pendent de DAT-02.3", "\n")
cat("Original conservat; control de qualitat definitiu pendent de DAT-02.2.\n")

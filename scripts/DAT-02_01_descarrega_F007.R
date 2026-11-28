# ==========================================
# DAT-02.1 - Descàrrega de F007
# Font: Portal de Dades de Barcelona (exportació ZIP manual)
# Període del TFM: 2015-2025; exportació històrica: 1997-2025
# ==========================================

carpeta <- "dades/originals/F007"
ruta_registre <- "metadades/registre_procedencia_F007.csv"
membres_esperats <- c("Metadata.txt", "Taula estadistica.csv")

# 1. Comprovar que som a l'arrel del projecte
stopifnot(dir.exists("scripts"), dir.exists("metadades"))
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. Conservar l'exportació original sense sobreescriure-la
fitxers_zip <- list.files(carpeta, pattern = "\\.zip$", full.names = TRUE,
                          ignore.case = TRUE)

if (length(fitxers_zip) == 0L) {
  cat("Selecciona el ZIP original descarregat del Portal de Dades.\n")
  origen <- file.choose()
  stopifnot(file.exists(origen), grepl("\\.zip$", origen, ignore.case = TRUE))

  contingut_origen <- utils::unzip(origen, list = TRUE)$Name
  stopifnot(setequal(contingut_origen, membres_esperats))

  # Evitar incorporar per error el ZIP de F006 o una altra taula
  con_meta <- unz(origen, "Metadata.txt", open = "r")
  linies_meta <- tryCatch(
    readLines(con_meta, warn = FALSE, encoding = "latin1"),
    finally = close(con_meta)
  )
  stopifnot(
    any(grepl("ztp8tiks8r", linies_meta, fixed = TRUE)),
    any(grepl("emigrants", linies_meta, ignore.case = TRUE))
  )

  ruta_zip <- file.path(carpeta, basename(origen))
  md5_origen <- unname(as.character(tools::md5sum(origen)))

  if (file.exists(ruta_zip)) {
    stopifnot(identical(
      md5_origen,
      unname(as.character(tools::md5sum(ruta_zip)))
    ))
  } else {
    stopifnot(isTRUE(file.copy(origen, ruta_zip, overwrite = FALSE)))
  }
  stopifnot(identical(
    md5_origen,
    unname(as.character(tools::md5sum(ruta_zip)))
  ))
} else {
  if (length(fitxers_zip) != 1L) {
    stop("Hi ha més d'un ZIP a dades/originals/F007; cal revisar-ho.")
  }
  ruta_zip <- fitxers_zip[[1]]
}

# 3. Verificar el ZIP i la distribució de columnes del CSV
stopifnot(file.info(ruta_zip)$size > 0)
contingut <- utils::unzip(ruta_zip, list = TRUE)
stopifnot(setequal(contingut$Name, membres_esperats))

# Confirmar que el ZIP conservat és efectivament la font F007
con_meta <- unz(ruta_zip, "Metadata.txt", open = "r")
linies_meta <- tryCatch(
  readLines(con_meta, warn = FALSE, encoding = "latin1"),
  finally = close(con_meta)
)
stopifnot(
  any(grepl("ztp8tiks8r", linies_meta, fixed = TRUE)),
  any(grepl("emigrants", linies_meta, ignore.case = TRUE))
)

connexio <- unz(ruta_zip, "Taula estadistica.csv", open = "r")
linies <- tryCatch(
  readLines(connexio, warn = FALSE, encoding = "latin1"),
  finally = close(connexio)
)
stopifnot(length(linies) >= 3L)

camps <- strsplit(linies, ";", fixed = TRUE)
capcalera_anys <- camps[[1]]
capcalera_nacionalitat <- camps[[2]]
anys <- suppressWarnings(as.integer(capcalera_anys[-(1:3)]))

stopifnot(
  capcalera_anys[[1]] == "Territori",
  capcalera_anys[[3]] == "Sexe",
  identical(anys, 1997:2025),
  length(capcalera_nacionalitat) == 3L + 4L * length(anys),
  all(lengths(camps[-1]) == length(capcalera_nacionalitat)),
  length(camps) - 2L == 132L,
  identical(unique(capcalera_nacionalitat[4:7]),
            c("Espanya", "Resta de la Unió Europea", "Resta del món", "No consta"))
)

md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(grepl("^[a-f0-9]{32}$", md5_zip))

# 4. Si existeix registre, verificar que el ZIP continua intacte
if (file.exists(ruta_registre)) {
  registre <- read.csv(ruta_registre, colClasses = "character",
                       fileEncoding = "UTF-8-BOM", check.names = FALSE)
  stopifnot(
    nrow(registre) == 1L,
    "md5" %in% names(registre),
    identical(registre$md5, md5_zip)
  )
}

# 5. Resum
cat("\nDAT-02.1 - ADQUISICIÓ F007\n")
cat("ZIP conservat:", ruta_zip, "\n")
cat("Mida ZIP (KB):", round(file.info(ruta_zip)$size / 1024, 1), "\n")
cat("Contingut:", paste(contingut$Name, collapse = "; "), "\n")
cat("Anys exportats:", min(anys), "-", max(anys), "\n")
cat("Cobertura 2015-2025: completa\n")
cat("Files de dades:", length(linies) - 2L, "\n")
cat("MD5 ZIP:", md5_zip, "\n")
cat("Registre:", if (file.exists(ruta_registre))
  "MD5 coincident amb el registre" else "pendent de DAT-02.3", "\n")
cat("Original verificat; qualitat dels valors pendent de DAT-02.2.\n")

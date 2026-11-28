# ==========================================
# DAT-02.1 - Adquisicio i verificacio de F008
# Font: Portal Barcelona Dades (exportacio ZIP manual)
# Periode del TFM: 2015-2025; exportacio historica: 1997-2025
# ==========================================

carpeta <- "dades/originals/F008"
ruta_registre <- "metadades/registre_procedencia_F008.csv"
membres_esperats <- c("Metadata.txt", "Taula estadistica.csv")
id_taula <- "r0xu98ughy"

# 1. Comprovar que som a l'arrel del projecte
stopifnot(dir.exists("scripts"), dir.exists("metadades"))
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. Conservar el ZIP original sense sobreescriure'l
fitxers_zip <- list.files(carpeta, pattern = "\\.zip$", full.names = TRUE,
                          ignore.case = TRUE)

if (length(fitxers_zip) == 0L) {
  cat("Selecciona el ZIP original de F008 descarregat del portal.\n")
  origen <- file.choose()
  stopifnot(file.exists(origen), grepl("\\.zip$", origen, ignore.case = TRUE))

  contingut_origen <- utils::unzip(origen, list = TRUE)$Name
  stopifnot(setequal(contingut_origen, membres_esperats))

  con_meta <- unz(origen, "Metadata.txt", open = "r")
  linies_meta <- tryCatch(
    readLines(con_meta, warn = FALSE, encoding = "latin1"),
    finally = close(con_meta)
  )
  stopifnot(
    any(grepl(id_taula, linies_meta, fixed = TRUE)),
    any(grepl("Canvis de domicili", linies_meta, fixed = TRUE)),
    any(grepl("districte de baixa", linies_meta, fixed = TRUE))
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
    stop("Hi ha mes d'un ZIP a dades/originals/F008; cal revisar-ho.")
  }
  ruta_zip <- fitxers_zip[[1]]
}

# 3. Verificar els continguts i la identificacio de la font
stopifnot(file.info(ruta_zip)$size > 0)
contingut <- utils::unzip(ruta_zip, list = TRUE)
stopifnot(setequal(contingut$Name, membres_esperats))

con_meta <- unz(ruta_zip, "Metadata.txt", open = "r")
linies_meta <- tryCatch(
  readLines(con_meta, warn = FALSE, encoding = "latin1"),
  finally = close(con_meta)
)
stopifnot(
  any(grepl(id_taula, linies_meta, fixed = TRUE)),
  any(grepl("Canvis de domicili", linies_meta, fixed = TRUE)),
  any(grepl("districte de baixa", linies_meta, fixed = TRUE))
)

# 4. Verificar l'estructura del CSV: anys x 6 titulacions
con_csv <- unz(ruta_zip, "Taula estadistica.csv", open = "r")
linies <- tryCatch(
  readLines(con_csv, warn = FALSE, encoding = "latin1"),
  finally = close(con_csv)
)
stopifnot(length(linies) >= 3L)

camps <- strsplit(linies, ";", fixed = TRUE)
capcalera_anys <- camps[[1]]
capcalera_titulacions <- camps[[2]]
anys <- suppressWarnings(as.integer(capcalera_anys[-(1:2)]))
titulacions <- capcalera_titulacions[3:8]
files <- camps[-(1:2)]

stopifnot(
  length(capcalera_anys) == 31L,
  capcalera_anys[[1]] == "Territori",
  grepl("^Districte d", capcalera_anys[[2]]),
  identical(anys, 1997:2025),
  length(capcalera_titulacions) == 2L + 6L * length(anys),
  identical(capcalera_titulacions[1:2], capcalera_anys[1:2]),
  length(unique(titulacions)) == 6L,
  all(vapply(seq_along(anys), function(i) {
    inici <- 3L + 6L * (i - 1L)
    identical(capcalera_titulacions[inici:(inici + 5L)], titulacions)
  }, logical(1))),
  length(files) == 100L,
  all(lengths(files) == length(capcalera_titulacions))
)

territoris <- do.call(rbind, lapply(files, function(fila) fila[1:2]))
colnames(territoris) <- c("baixa", "alta")
stopifnot(
  length(unique(territoris[, "baixa"])) == 10L,
  length(unique(territoris[, "alta"])) == 10L,
  !anyDuplicated(data.frame(territoris, check.names = FALSE)),
  all(nzchar(territoris)),
  all(grepl("Districte", territoris[, "baixa"], fixed = TRUE)),
  all(grepl("Districte", territoris[, "alta"], fixed = TRUE))
)

md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(grepl("^[a-f0-9]{32}$", md5_zip))

# 5. Si existeix el registre, comprovar que l'original es mante intacte
if (file.exists(ruta_registre)) {
  registre <- read.csv(ruta_registre, colClasses = "character",
                       fileEncoding = "UTF-8-BOM", check.names = FALSE)
  stopifnot(
    nrow(registre) == 1L,
    "md5" %in% names(registre),
    identical(registre$md5, md5_zip)
  )
}

# 6. Resum
cat("\nDAT-02.1 - ADQUISICIO F008\n")
cat("ZIP conservat:", ruta_zip, "\n")
cat("Mida ZIP (KB):", round(file.info(ruta_zip)$size / 1024, 1), "\n")
cat("Contingut:", paste(contingut$Name, collapse = "; "), "\n")
cat("Anys exportats:", min(anys), "-", max(anys), "\n")
cat("Cobertura 2015-2025: completa\n")
cat("Files de dades:", length(files), "\n")
cat("Districtes de baixa:", length(unique(territoris[, "baixa"])), "\n")
cat("Districtes d'alta:", length(unique(territoris[, "alta"])), "\n")
cat("Titulacions per any:", length(titulacions), "\n")
cat("MD5 ZIP:", md5_zip, "\n")
cat("Registre:", if (file.exists(ruta_registre))
  "MD5 coincident amb el registre" else "pendent de DAT-02.3", "\n")
cat("Original verificat; qualitat dels valors pendent de DAT-02.2.\n")

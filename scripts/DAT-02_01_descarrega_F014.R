# ==========================================
# DAT-02.1 - Adquisició i verificació de F014
# Font: Portal Barcelona Dades - Habitatges d'ús turístic
# Període del TFM: 2015-2025 (segons cobertura de cada sèrie)
# Adquisició: exportació ZIP manual; conservar els originals
# ==========================================

# 1. Localitzar les tres exportacions originals
carpeta <- "dades/originals/F014"
ruta_registre <- "metadades/registre_procedencia_F014.csv"

fonts <- data.frame(
  serie = c("HUT", "Places_HUT", "Allotjaments_categoria"),
  fitxer = c(
    "Taula estadistica - Nombre d’habitatges d’ús turístic.zip",
    "Taula estadistica - Nombre de places en habitatges d’ús turístic.zip",
    "Taula estadistica - Nombre d’establiments d’allotjament d’ús turístic per categoria.zip"
  ),
  id_taula = c("z1wuyvykvf", "ftctbvvqol", "yk4kuwmhzf"),
  md5_esperat = c(
    "5425ada9a2298c97deba799c7335e64b",
    "1e4ed8eb123824f4e1f5ab7afdc9bb6b",
    "95c2f1e709950f0f412e96ba29885fc4"
  ),
  stringsAsFactors = FALSE
)

stopifnot(dir.exists("scripts"), dir.exists("metadades"))
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

rutes <- file.path(carpeta, fonts$fitxer)
zip_disponibles <- list.files(carpeta, pattern = "\\.zip$",
                              full.names = FALSE, ignore.case = TRUE)
if (!setequal(zip_disponibles, fonts$fitxer) ||
    length(zip_disponibles) != nrow(fonts)) {
  stop("F014: cal conservar exactament els tres ZIP originals a ", carpeta,
       ". Revisa els noms i els fitxers disponibles.")
}

# 2. Comprovar integritat, contingut i identificació de cada ZIP
llegir_text_zip <- function(ruta, membre, n = -1L) {
  con <- unz(ruta, membre, open = "r")
  on.exit(close(con))
  linies <- readLines(con, n = n, warn = FALSE)
  text <- iconv(linies, from = "CP1252", to = "UTF-8", sub = NA)
  stopifnot(!anyNA(text))
  text
}

comprovar_original <- function(i) {
  ruta <- rutes[i]
  stopifnot(file.exists(ruta), file.info(ruta)$size > 0L)
  membres <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(length(membres) == 2L,
            setequal(membres, c("Metadata.txt", "Taula estadistica.csv")))

  meta <- llegir_text_zip(ruta, "Metadata.txt")
  stopifnot(
    any(grepl(fonts$id_taula[i], meta, fixed = TRUE)),
    any(grepl("^Titol:", meta)),
    any(grepl("^Unitat: Nombre$", meta)),
    any(grepl("^Llicencia: CC BY 4.0$", meta))
  )

  capcalera <- llegir_text_zip(ruta, "Taula estadistica.csv", n = 1L)
  columnes <- strsplit(capcalera, ";", fixed = TRUE)[[1L]]
  claus <- if (fonts$serie[i] == "Allotjaments_categoria") {
    c("Territori", "Categoria allotjament")
  } else "Territori"
  anys <- if (fonts$serie[i] == "HUT") 2014:2025 else 2017:2025
  stopifnot(identical(columnes, c(claus, paste0("31 Des. ", anys))))

  md5 <- unname(as.character(tools::md5sum(ruta)))
  if (!identical(md5, fonts$md5_esperat[i])) {
    stop("F014: el MD5 no coincideix amb l'original verificat: ",
         basename(ruta))
  }
  data.frame(
    serie = fonts$serie[i], fitxer = basename(ruta),
    mida_bytes = as.numeric(file.info(ruta)$size),
    md5 = md5, cobertura_export = paste0(min(anys), "-", max(anys)),
    stringsAsFactors = FALSE
  )
}

resum <- do.call(rbind, lapply(seq_len(nrow(fonts)), comprovar_original))
rownames(resum) <- NULL

# 3. Si ja hi ha registre, verificar les empremtes sense modificar-lo
if (file.exists(ruta_registre)) {
  existent <- utils::read.csv(ruta_registre, colClasses = "character",
                              fileEncoding = "UTF-8-BOM",
                              stringsAsFactors = FALSE)
  stopifnot(all(c("serie", "fitxer", "md5") %in% names(existent)),
            nrow(existent) == 3L,
            !anyDuplicated(existent$serie))
  idx <- match(resum$serie, existent$serie)
  stopifnot(!anyNA(idx),
            identical(existent$fitxer[idx], resum$fitxer),
            identical(existent$md5[idx], resum$md5))
}

# 4. Resum
cat("\nDAT-02.1 - ADQUISICIÓ F014\n")
print(resum, row.names = FALSE)
cat("ZIP originals verificats:", nrow(resum), "de 3\n")
cat("Registre de procedència:", if (file.exists(ruta_registre))
  "MD5 coincidents" else "pendent de DAT-02.3", "\n")
cat("Originals conservats sense modificacions.\n")

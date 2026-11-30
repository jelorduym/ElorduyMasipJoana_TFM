# ==========================================
# DAT-02.3 - Registre de procedència de F014
# Font: Portal Barcelona Dades - Habitatges d'ús turístic
# Període del TFM: 2015-2025 (segons cobertura de cada sèrie)
# ==========================================

# 1. Localitzar els originals i la destinació
carpeta <- "dades/originals/F014"
sortida <- "metadades/registre_procedencia_F014.csv"

fonts <- data.frame(
  serie = c("HUT", "Places_HUT", "Allotjaments_categoria"),
  fitxer = c(
    "Taula estadistica - Nombre d’habitatges d’ús turístic.zip",
    "Taula estadistica - Nombre de places en habitatges d’ús turístic.zip",
    "Taula estadistica - Nombre d’establiments d’allotjament d’ús turístic per categoria.zip"
  ),
  id_taula = c("z1wuyvykvf", "ftctbvvqol", "yk4kuwmhzf"),
  stringsAsFactors = FALSE
)

stopifnot(dir.exists("scripts"), dir.exists("metadades"), dir.exists(carpeta))
rutes <- file.path(carpeta, fonts$fitxer)
stopifnot(all(file.exists(rutes)),
          length(list.files(carpeta, pattern = "\\.zip$", ignore.case = TRUE)) == 3L)

# 2. Obtenir els MD5 interns i les metadades originals
registrar_original <- function(i) {
  ruta <- rutes[i]
  membres <- c("Metadata.txt", "Taula estadistica.csv")
  contingut <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(length(contingut) == 2L, setequal(contingut, membres))

  tmp <- tempfile(pattern = "F014_registre_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(ruta, files = membres, exdir = tmp)
  rutes_internes <- file.path(tmp, membres)
  stopifnot(all(file.exists(rutes_internes)))
  md5_interns <- unname(as.character(tools::md5sum(rutes_internes)))

  linies <- readLines(rutes_internes[1L], warn = FALSE, encoding = "bytes")
  meta <- iconv(linies, from = "CP1252", to = "UTF-8", sub = NA)
  stopifnot(!anyNA(meta))
  extreu <- function(camp) {
    linia <- grep(paste0("^", camp, "[[:space:]]*:"), meta, value = TRUE)
    if (length(linia) != 1L) stop("F014: metadada absent o duplicada: ", camp)
    trimws(sub("^[^:]+:[[:space:]]*", "", linia))
  }
  url <- extreu("Enllac de l'aplicacio")
  titol <- extreu("Titol")
  unitat <- extreu("Unitat")
  llicencia <- extreu("Llicencia")
  publicacio <- extreu("Data de publicacio")
  stopifnot(grepl(fonts$id_taula[i], url, fixed = TRUE),
            nzchar(titol), identical(unitat, "Nombre"),
            identical(llicencia, "CC BY 4.0"), nzchar(publicacio))

  capcalera <- readLines(rutes_internes[2L], n = 1L,
                         warn = FALSE, encoding = "bytes")
  capcalera <- iconv(capcalera, from = "CP1252", to = "UTF-8", sub = NA)
  stopifnot(length(capcalera) == 1L, !is.na(capcalera))
  columnes <- strsplit(capcalera, ";", fixed = TRUE)[[1L]]
  claus <- if (fonts$serie[i] == "Allotjaments_categoria") {
    c("Territori", "Categoria allotjament")
  } else "Territori"
  anys <- if (fonts$serie[i] == "HUT") 2014:2025 else 2017:2025
  stopifnot(identical(columnes, c(claus, paste0("31 Des. ", anys))))

  data.frame(
    id_font = "F014", serie = fonts$serie[i], fitxer = fonts$fitxer[i],
    url = url, ruta_local = ruta, mida_bytes = as.character(file.info(ruta)$size),
    md5 = unname(as.character(tools::md5sum(ruta))),
    fitxer_csv_intern = "Taula estadistica.csv",
    md5_csv = md5_interns[2L],
    fitxer_metadades_intern = "Metadata.txt",
    md5_metadades = md5_interns[1L],
    titol = titol, unitat = unitat,
    data_publicacio_metadades = publicacio, llicencia = llicencia,
    cobertura_export = paste0(min(anys), "-", max(anys)),
    periode_tfm = "2015-2025", periodicitat = "Anual (31 de desembre)",
    anys_exportats = as.character(length(anys)),
    anys_tfm = as.character(sum(anys %in% 2015:2025)),
    via_adquisicio = "Exportació ZIP manual del Portal Barcelona Dades",
    stringsAsFactors = FALSE
  )
}

registre <- do.call(rbind, lapply(seq_len(nrow(fonts)), registrar_original))
rownames(registre) <- NULL
stopifnot(nrow(registre) == 3L,
          identical(registre$serie, fonts$serie),
          all(grepl("^[0-9a-f]{32}$", registre$md5)),
          all(grepl("^[0-9a-f]{32}$", registre$md5_csv)),
          all(grepl("^[0-9a-f]{32}$", registre$md5_metadades)))

# 3. Crear o verificar el registre; mai sobreescriure'l silenciosament
llegir_registre <- function(ruta) {
  dades <- utils::read.csv(ruta, colClasses = "character",
                           fileEncoding = "UTF-8-BOM",
                           check.names = FALSE, stringsAsFactors = FALSE)
  rownames(dades) <- NULL
  dades
}

if (file.exists(sortida)) {
  if (!identical(llegir_registre(sortida), registre)) {
    stop("F014: registre existent amb estructura o valors diferents. ",
         "Conserva l'anterior amb un altre nom abans de crear el nou.")
  }
  cat("Registre existent: verificat sense modificacions.\n")
} else {
  utils::write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(identical(llegir_registre(sortida), registre))
  cat("Registre de procedència creat.\n")
}

# 4. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F014\n")
print(registre[, c("serie", "cobertura_export", "mida_bytes", "md5")],
      row.names = FALSE)
cat("Originals verificats: 3 ZIP i 6 fitxers interns\n")
cat("MD5 registrats: 9 de 9\n")
cat("Registre:", sortida, "\n")
cat("Originals modificats: NO\n")

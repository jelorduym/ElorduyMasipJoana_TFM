# ==========================================
# DAT-02.1 - Adquisició i verificació de F004-PAIS
# Font: Ajuntament de Barcelona - Portal Barcelona Dades
# Període del TFM: 2015-2025
# ==========================================

# Els originals són dos ZIP exportats manualment des del portal.
# Cada ZIP conté Metadata.txt i Taula estadistica.csv (text Latin-1).
# El CSV de país i sexe presenta dues files de capçalera.
# No s'extreuen, modifiquen ni sobreescriuen els originals.

carpeta <- "dades/originals/F004-PAIS"
ruta_registre <- "metadades/registre_procedencia_F004-PAIS.csv"

taules <- data.frame(
  taula = c("pais_naixement", "pais_naixement_sexe"),
  fitxer = c(
    "Taula estadistica - Població per país de naixement.zip",
    "Taula estadistica - Població per país de naixement i sexe.zip"
  ),
  id_portal = c("nl93s2aon7", "5xcrmwjp8p"),
  titol = c("Població per país de naixement",
            "Població per país de naixement i sexe"),
  stringsAsFactors = FALSE
)

rutes <- file.path(carpeta, taules$fitxer)

# 1. Comprovar els ZIP originals adquirits des del visor
pendents <- which(!file.exists(rutes))
if (length(pendents)) {
  cat("\nDAT-02.1 - ZIP ORIGINALS PENDENTS (F004-PAIS)\n")
  for (i in pendents) {
    cat("\nTaula:", taules$taula[i],
        "\nFitxa: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/",
        taules$id_portal[i],
        "\nDesa el ZIP descarregat sense descomprimir a:", rutes[i], "\n",
        sep = "")
  }
  stop("Falten ", length(pendents), " ZIP originals. ",
       "No s'ha creat ni modificat cap fitxer.", call. = FALSE)
}

# 2. Llegir un fitxer intern directament del ZIP, sense extreure'l.
# Llegim els bytes i convertim explícitament Latin-1 a UTF-8:
# l'argument encoding d'unz() no garanteix aquesta conversió del contingut.
llegir_zip <- function(ruta, nom_intern, mida_interna) {
  stopifnot(length(mida_interna) == 1L, !is.na(mida_interna),
            mida_interna > 0, mida_interna <= .Machine$integer.max)
  connexio <- unz(ruta, nom_intern, open = "rb")
  on.exit(close(connexio), add = TRUE)
  bytes <- readBin(connexio, what = "raw", n = as.integer(mida_interna))
  stopifnot(length(bytes) == mida_interna)
  text <- iconv(rawToChar(bytes), from = "latin1", to = "UTF-8", sub = NA)
  stopifnot(length(text) == 1L, !is.na(text))
  strsplit(text, "\r\n|\n|\r", perl = TRUE)[[1L]]
}

validar_zip <- function(i) {
  ruta <- rutes[i]
  mida <- file.info(ruta)$size
  stopifnot(!is.na(mida), mida > 0)

  llista <- utils::unzip(ruta, list = TRUE)
  interns <- c("Metadata.txt", "Taula estadistica.csv")
  stopifnot(nrow(llista) == 2L, setequal(llista$Name, interns),
            all(llista$Length > 0))

  meta <- llegir_zip(ruta, "Metadata.txt",
                     llista$Length[match("Metadata.txt", llista$Name)])
  url_esperada <- paste0(
    "https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/",
    taules$id_portal[i]
  )
  stopifnot(
    any(grepl(url_esperada, meta, fixed = TRUE)),
    any(grepl(paste0("Titol: ", taules$titol[i]), meta, fixed = TRUE)),
    any(grepl("Llicencia: CC BY 4.0", meta, fixed = TRUE))
  )

  linies <- llegir_zip(ruta, "Taula estadistica.csv",
                       llista$Length[match("Taula estadistica.csv", llista$Name)])
  stopifnot(length(linies) > 2L)
  camps <- strsplit(linies, ";", fixed = TRUE)
  capcalera <- camps[[1L]]
  amb_sexe <- identical(taules$taula[i], "pais_naixement_sexe")
  primer_any <- if (amb_sexe) 2L else 3L

  stopifnot(
    identical(capcalera[1L], if (amb_sexe)
      "País de naixement" else "Territori"),
    if (amb_sexe) TRUE else identical(capcalera[2L], "País de naixement")
  )

  anys_text <- capcalera[seq.int(primer_any, length(capcalera))]
  stopifnot(all(grepl("^01 Gen\\. [0-9]{4}$", anys_text)))
  anys <- as.integer(sub("^01 Gen\\. ", "", anys_text))
  stopifnot(
    identical(anys, seq.int(min(anys), max(anys))),
    all(2015:2025 %in% anys)
  )

  if (amb_sexe) {
    stopifnot(
      length(camps[[2L]]) == 1L + 2L * length(anys),
      identical(camps[[2L]][-1L], rep(c("Dona", "Home"), length(anys))),
      all(lengths(camps[-c(1L, 2L)]) == 1L + 2L * length(anys))
    )
    registres <- length(linies) - 2L
  } else {
    stopifnot(all(lengths(camps) == 2L + length(anys)))
    registres <- length(linies) - 1L
  }

  data.frame(
    taula = taules$taula[i],
    fitxer = taules$fitxer[i],
    mida_KB = round(mida / 1024, 1),
    md5 = unname(as.character(tools::md5sum(ruta))),
    registres_csv = registres,
    any_inici = min(anys),
    any_final = max(anys),
    files_capcalera = if (amb_sexe) 2L else 1L,
    stringsAsFactors = FALSE
  )
}

# 3. Validar els dos ZIP i els seus CSV interns
resultat <- do.call(rbind, lapply(seq_along(rutes), validar_zip))
stopifnot(all(grepl("^[a-f0-9]{32}$", resultat$md5)))

# 4. Si el registre de procedència existeix, comprovar els MD5
if (file.exists(ruta_registre)) {
  registre <- read.csv(
    ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
    check.names = FALSE, na.strings = character()
  )
  stopifnot(
    all(c("id_font", "taula", "fitxer", "ruta_local", "md5") %in%
          names(registre)),
    nrow(registre) == 2L,
    identical(registre$id_font, rep("F004-PAIS", 2L)),
    identical(registre$taula, taules$taula),
    identical(registre$fitxer, taules$fitxer),
    identical(registre$ruta_local, rutes),
    identical(tolower(registre$md5), resultat$md5)
  )
}

# 5. Resum de l'adquisició (sense generar derivats)
cat("\nDAT-02.1 - ADQUISICIÓ F004-PAIS\n")
print(resultat, row.names = FALSE)
cat("Originals disponibles: 2 de 2 ZIP\n")
cat("Contingut de cada ZIP: Metadata.txt + Taula estadistica.csv\n")
cat("Codificació interna dels CSV: Latin-1; separador: punt i coma\n")
cat("Període del TFM 2015-2025: disponible a tots dos CSV\n")
cat("MD5: calculats; registre:", if (file.exists(ruta_registre))
  "verificat" else "pendent de DAT-02.3", "\n")
cat("Originals conservats sense descompressió ni modificacions.\n")
cat("Qualitat dels valors i comparabilitat: pendents de DAT-02.2.\n")

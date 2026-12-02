# ==========================================
# DAT-02.2 - Control de qualitat de F003-ALT
# Font: INE - Atles de distribució de renda de les llars (ADRH)
# Període: 2015-2024 (cobertura publicada, a verificar)
# ==========================================

carpeta <- "dades/originals/F003-ALT"
ruta <- file.path(carpeta, "30896.csv")
ruta_registre <- "metadades/registre_procedencia_F003-ALT.csv"
anys_previstos <- 2015:2024
columnes_esperades <- c(
  "Municipios", "Distritos", "Secciones",
  "Indicadores de renta media y mediana", "Periodo", "Total"
)
claus <- columnes_esperades[1:5]

# 1. Verificar el registre de procedència i l'original
stopifnot(file.exists(ruta), file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == 1L,
  identical(registre$id_font, "F003-ALT"),
  identical(registre$taula_ine, "30896"),
  identical(registre$ruta_local, ruta),
  identical(
    registre$md5,
    unname(as.character(tools::md5sum(ruta)))
  )
)

# 2. Llegir la taula original sense transformar les dades
connexio <- file(ruta, open = "rb")
bom <- readBin(connexio, what = "raw", n = 3L)
close(connexio)
codificacio <- if (identical(bom, as.raw(c(239, 187, 191)))) {
  "UTF-8-BOM"
} else {
  "latin1"
}

d <- read.csv2(
  ruta, colClasses = "character", fileEncoding = codificacio,
  na.strings = character(), check.names = FALSE
)
stopifnot(
  nrow(d) > 0L,
  setequal(names(d), columnes_esperades)
)
ordre_diferent <- !identical(names(d), columnes_esperades)

stopifnot(
  all(grepl("^[0-9]{4}$", d$Periodo)),
  !anyNA(d$Periodo)
)
anys <- sort(unique(as.integer(d$Periodo)))
indicadors <- sort(unique(d[["Indicadores de renta media y mediana"]]))

# 3. Identificar valors i claus, sense imputacions
valors <- trimws(d$Total)
valors[is.na(valors)] <- ""

numeric_valid <- grepl(
  "^[-+]?([0-9]+([.,][0-9]+)?|[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?)$",
  valors
)
dos_punts <- valors == ".."
guio <- valors == "-"
buit <- valors == ""
altres <- !(numeric_valid | dos_punts | guio | buit)

# Les dimensions territorialment jeràrquiques poden tenir buits
# als totals; només es consideren essencials municipi, indicador i any.
claus_essencials <- c(
  "Municipios", "Indicadores de renta media y mediana", "Periodo"
)
claus_buides <- Reduce(`|`, lapply(d[claus_essencials], function(x) {
  is.na(x) | trimws(x) == ""
}))
claus_duplicades <- duplicated(d[claus])

# Selecció només diagnòstica de Barcelona, sense filtrar l'original.
municipis <- trimws(d$Municipios)
barcelona <- grepl(
  "(^|[[:space:]])Barcelona($|[[:space:]])",
  municipis, ignore.case = TRUE
)
stopifnot(any(barcelona))

seccions <- trimws(d$Secciones)
seccio_identificada <- !is.na(seccions) & seccions != "" &
  !grepl("^Total", seccions, ignore.case = TRUE)

# 4. Resum de qualitat per anualitat
comprovar_any <- function(any) {
  i <- which(d$Periodo == as.character(any))
  ib <- i[barcelona[i]]
  is <- ib[seccio_identificada[ib]]

  data.frame(
    any = any,
    registres = length(i),
    municipis_observats = length(unique(d$Municipios[i])),
    indicadors_observats = length(unique(
      d[["Indicadores de renta media y mediana"]][i]
    )),
    registres_barcelona = length(ib),
    etiquetes_seccio_barcelona = length(unique(paste(
      d$Distritos[is], d$Secciones[is], sep = "|"
    ))),
    valors_numerics = sum(numeric_valid[i]),
    valors_dos_punts = sum(dos_punts[i]),
    valors_guio = sum(guio[i]),
    valors_buits = sum(buit[i]),
    altres_no_numerics = sum(altres[i]),
    claus_essencials_buides = sum(claus_buides[i]),
    claus_duplicades = sum(claus_duplicades[i])
  )
}

qualitat <- do.call(rbind, lapply(anys, comprovar_any))
rownames(qualitat) <- NULL

stopifnot(
  all(with(qualitat,
           registres == valors_numerics + valors_dos_punts +
             valors_guio + valors_buits + altres_no_numerics
  )),
  sum(qualitat$registres) == nrow(d)
)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F003-ALT\n")
print(qualitat, row.names = FALSE)
cat("\nANYS OBSERVATS:", paste(anys, collapse = ", "), "\n")
cat("Anys previstos coincidents:", setequal(anys, anys_previstos), "\n")
cat("Ordre de columnes diferent:", ordre_diferent, "\n")
cat("Municipi Barcelona identificat com:",
    paste(unique(d$Municipios[barcelona]), collapse = "; "), "\n")
cat("\nINDICADORS OBSERVATS\n")
print(data.frame(indicador = indicadors), row.names = FALSE)
cat("\nALTRES SIMBOLS OBSERVATS\n")
print(head(sort(unique(valors[altres])), 20L))

# 5. Disponibilitat per indicador i any (província i Barcelona)
combinacions <- unique(d[c(
  "Periodo", "Indicadores de renta media y mediana"
)])
combinacions <- combinacions[order(
  as.integer(combinacions$Periodo),
  combinacions[["Indicadores de renta media y mediana"]]
), , drop = FALSE]

disponibilitat <- do.call(rbind, lapply(seq_len(nrow(combinacions)),
                                        function(j) {
                                          any <- combinacions$Periodo[j]
                                          indicador <- combinacions[["Indicadores de renta media y mediana"]][j]
                                          i <- which(d$Periodo == any &
                                                       d[["Indicadores de renta media y mediana"]] == indicador)
                                          data.frame(
                                            any = as.integer(any), indicador = indicador,
                                            registres = length(i), registres_barcelona = sum(barcelona[i]),
                                            numerics = sum(numeric_valid[i]),
                                            dos_punts = sum(dos_punts[i]), guions = sum(guio[i]),
                                            buits = sum(buit[i]), altres = sum(altres[i]),
                                            stringsAsFactors = FALSE
                                          )
                                        }
))
rownames(disponibilitat) <- NULL

# ==========================================
# DAT-02.2a - Documentació de qualitat F003-ALT
# Font: INE - Atles de distribució de renda de les llars (ADRH)
# Període: segons anualitats observades
# ==========================================

# 6. Desar els resultats sense substituir versions diferents
escriure_csv <- function(dades, ruta_sortida) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal))
  write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta_sortida)) {
    stopifnot(identical(
      readLines(ruta_sortida, encoding = "UTF-8", warn = FALSE),
      readLines(temporal, encoding = "UTF-8", warn = FALSE)
    ))
  } else {
    if (!file.copy(temporal, ruta_sortida)) {
      stop("No s'ha pogut desar: ", ruta_sortida)
    }
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F003-ALT.csv"
ruta_disponibilitat <- "metadades/disponibilitat_indicadors_F003-ALT.csv"
ruta_notes <- "metadades/notes_qualitat_F003-ALT.md"
escriure_csv(qualitat, ruta_qualitat)
escriure_csv(disponibilitat, ruta_disponibilitat)

# 7. Notes de cobertura i incidències; no es transformen indicadors
simbols <- sort(unique(valors[altres]))
notes <- c(
  "# Control de qualitat - F003-ALT",
  "",
  "Font: INE - Atles de distribució de renda de les llars (ADRH).",
  "Taula: 30896 - Indicadors de renda mitjana i mediana.",
  paste0("Anys observats: ", paste(anys, collapse = ", "), "."),
  paste0("Coincidència amb el període publicat 2015-2024: ",
         if (setequal(anys, anys_previstos)) "sí." else "no."),
  "",
  "## Estructura i cobertura",
  "",
  "- Un únic CSV original de la província de Barcelona.",
  "- Dimensions: municipi, districte, secció, indicador i any.",
  "- No s'ha filtrat ni alterat el fitxer original.",
  paste0("- Registres analitzats: ", nrow(d), "."),
  paste0("- Registres identificats per a Barcelona: ",
         sum(barcelona), "."),
  paste0("- Indicadors diferents observats: ", length(indicadors), "."),
  "",
  "## Resultats del control",
  "",
  paste0("- Valors amb format numèric reconegut: ",
         sum(numeric_valid), "."),
  paste0("- Valors '..': ", sum(dos_punts),
         "; guions: ", sum(guio), "; buits: ", sum(buit), "."),
  paste0("- Altres valors no numèrics: ", sum(altres), "."),
  paste0("- Claus essencials buides: ", sum(claus_buides),
         "; claus duplicades: ", sum(claus_duplicades), "."),
  paste0("- Ordre de columnes diferent del previst: ",
         if (ordre_diferent) "sí." else "no."),
  paste0("- Altres símbols (fins a 20): ",
         if (length(simbols)) paste(head(simbols, 20L), collapse = ", ")
         else "cap", "."),
  "- Els símbols no s'han interpretat automàticament com a zeros.",
  "- El registre de procedència i el MD5 s'han verificat.",
  "",
  "## Comprovacions pendents",
  "",
  "- Significat oficial dels símbols i llindars de publicació.",
  "- Tipus d'unitat territorial a les files agregades i per secció.",
  "- Estabilitat i comparabilitat temporal de les seccions censals.",
  "- Selecció de l'indicador de renda neta per persona i contrast amb F003.",
  "- Criteris d'agregació territorial i integració amb altres fonts.",
  "",
  "## Resultats reproduïbles",
  "",
  paste0("- ", ruta_qualitat),
  paste0("- ", ruta_disponibilitat),
  paste0("- ", ruta_registre)
)

if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nRESUM DE COMPROVACIONS F003-ALT\n")
cat("Registres analitzats:", nrow(d), "\n")
cat("Registres de Barcelona:", sum(barcelona), "\n")
cat("Valors numèrics:", sum(numeric_valid), "\n")
cat("Altres no numèrics:", sum(altres), "\n")
cat("Claus duplicades:", sum(claus_duplicades), "\n")
cat("MD5 verificats: 1 de 1\n")
cat("\nDOCUMENTACIO F003-ALT\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat d'indicadors:", ruta_disponibilitat, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades; incidències a revisar, si n'hi ha.\n")

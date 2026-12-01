# ==========================================
# DAT-02.2 - Control de qualitat de F003
# Font: Open Data BCN
# Període: 2015-2023
# ==========================================

anys <- 2015:2023
carpeta <- "dades/originals/F003"
ruta_registre <- "metadades/registre_procedencia_F003.csv"
noms <- paste0(anys, "_renda_disponible_llars_per_persona.csv")
rutes <- file.path(carpeta, noms)
columnes_esperades <- c(
  "Any", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "Seccio_Censal", "Import_Euros"
)
claus <- c("Any", "Codi_Districte", "Seccio_Censal")

# 1. Verificar el registre de procedència i els originals
stopifnot(file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "any", "fitxer", "url", "ruta_local", "md5"
  )),
  identical(registre$id_font, rep("F003", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(file.exists(rutes)),
  identical(unname(as.character(tools::md5sum(rutes))), registre$md5)
)

# 2. Comprovar cada anualitat
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_renda_disponible_llars_per_persona.csv")
  )
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades)
  )

  # Validar la sintaxi dels imports sense transformar ni imputar dades.
  # Admet enters, decimals amb punt o coma, i milers amb punt i coma decimal.
  valors <- trimws(d$Import_Euros)
  buit <- is.na(valors) | valors == ""
  valors[is.na(valors)] <- ""
  numeric_valid <- grepl(
    "^([0-9]+([.,][0-9]+)?|[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?)$",
    valors
  )
  protegit <- valors == ".."
  guio <- valors == "-"
  altres <- !(numeric_valid | protegit | guio | buit)

  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))
  seccions <- length(unique(paste(
    d$Codi_Districte, d$Seccio_Censal, sep = "|"
  )))

  data.frame(
    any = any,
    registres = nrow(d),
    seccions = seccions,
    barris = length(unique(d$Codi_Barri)),
    districtes = length(unique(d$Codi_Districte)),
    any_correcte = identical(unique(d$Any), as.character(any)),
    ordre_columnes_diferent = !identical(
      names(d), columnes_esperades
    ),
    valors_numerics = sum(numeric_valid),
    valors_protegits = sum(protegit),
    valors_guio = sum(guio),
    valors_zero = sum(grepl("^0([.,]0+)?$", valors)),
    valors_buits = sum(buit),
    altres_no_numerics = sum(altres),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(d[claus])),
    altres_simbols = paste(sort(unique(valors[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )
}

# 3. Consolidar els resultats i validar la consistència estructural
qualitat_f003 <- do.call(rbind, lapply(anys, comprovar_any))
rownames(qualitat_f003) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F003\n")
print(qualitat_f003[c(
  "any", "registres", "seccions", "barris", "districtes",
  "any_correcte", "ordre_columnes_diferent", "valors_numerics",
  "valors_protegits", "valors_guio", "valors_zero",
  "valors_buits", "altres_no_numerics", "claus_buides",
  "claus_duplicades"
)], row.names = FALSE)

cat("\nALTRES SIMBOLS OBSERVATS\n")
print(qualitat_f003[c("any", "altres_simbols")],
      row.names = FALSE, right = FALSE)

stopifnot(
  identical(qualitat_f003$any, anys),
  all(qualitat_f003$any_correcte),
  !any(qualitat_f003$ordre_columnes_diferent),
  all(qualitat_f003$claus_buides == 0L),
  all(qualitat_f003$claus_duplicades == 0L),
  all(with(qualitat_f003,
           registres == valors_numerics + valors_protegits +
             valors_guio + valors_buits + altres_no_numerics
  ))
)

cat("\nRESUM DE COMPROVACIONS F003\n")
cat("Registres analitzats:", sum(qualitat_f003$registres), "\n")
cat("Seccions per anualitat:",
    paste(qualitat_f003$seccions, collapse = ", "), "\n")
cat("Valors numèrics:", sum(qualitat_f003$valors_numerics), "\n")
cat("Valors protegits:", sum(qualitat_f003$valors_protegits), "\n")
cat("Guions:", sum(qualitat_f003$valors_guio), "\n")
cat("Valors buits:", sum(qualitat_f003$valors_buits), "\n")
cat("Altres no numèrics:",
    sum(qualitat_f003$altres_no_numerics), "\n")
cat("Claus duplicades:", sum(qualitat_f003$claus_duplicades), "\n")
cat("MD5 verificats:", length(anys), "de", length(anys), "\n")
cat("No s'han imputat valors ni modificat els originals.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F003
# Font: Open Data BCN
# Període: 2015-2023
# ==========================================

# 4. Desar els resultats sense sobreescriure'n versions diferents
escriure_csv <- function(dades, ruta) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal))
  write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta)) {
    stopifnot(identical(
      readLines(ruta, encoding = "UTF-8", warn = FALSE),
      readLines(temporal, encoding = "UTF-8", warn = FALSE)
    ))
  } else {
    if (!file.copy(temporal, ruta)) stop("No s'ha pogut desar: ", ruta)
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F003.csv"
escriure_csv(qualitat_f003, ruta_qualitat)

# 5. Documentar cobertura i limitacions sense avançar les anàlisis
notes <- c(
  "# Control de qualitat - F003",
  "",
  "Font: Open Data BCN. Període publicat: 2015-2023.",
  "Renda disponible de les llars per càpita (Import_Euros).",
  "",
  "## Estructura i cobertura",
  "",
  "- Dades anuals per secció censal, amb codis de barri i districte.",
  "- Nou fitxers CSV originals (2015-2023).",
  "- No hi ha recursos anuals 2024-2025 dins la selecció verificada.",
  "- No es disposa de desagregació per sexe.",
  "",
  "## Resultats del control",
  "",
  paste0("- ", sum(qualitat_f003$registres),
         " registres publicats; ", sum(qualitat_f003$valors_numerics),
         " valors amb format numèric reconegut."),
  paste0("- ", sum(qualitat_f003$valors_protegits),
         " valors protegits (..); ", sum(qualitat_f003$valors_guio),
         " guions; ", sum(qualitat_f003$valors_buits), " buits."),
  paste0("- ", sum(qualitat_f003$altres_no_numerics),
         " altres valors no numèrics."),
  "- Anualitats, estructura, claus i integritat MD5 verificades.",
  "- La validació del format numèric no implica homogeneïtat metodològica.",
  "- Els valors absents o protegits no s'han equiparat a zero.",
  "- No s'han transformat els imports ni modificat els fitxers originals.",
  "",
  "## Comprovacions pendents",
  "",
  "- Comparabilitat de les seccions censals i delimitacions territorials.",
  "- Comparabilitat de les estimacions de renda entre anualitats.",
  "- Interpretació de les incidències i del format monetari, si escau.",
  "- Integració amb altres fonts i agregacions territorials.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F003.csv",
  "- metadades/registre_procedencia_F003.csv"
)
ruta_notes <- "metadades/notes_qualitat_F003.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F003\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

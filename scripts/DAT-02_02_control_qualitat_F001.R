# ==========================================
# DAT-02.2 - Control de qualitat de F001
# Font: Open Data BCN
# Període d'estudi: 2015-2025
# ==========================================

# 1. Configuració de la font
anys <- 2015:2025
carpeta <- "dades/originals/F001"
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "AEB", "Valor", "SEXE", "EDAT_Q"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "AEB", "SEXE", "EDAT_Q"
)

# 2. Comprovar cada anualitat
comprovar_any <- function(any) {
  fitxer <- file.path(
    carpeta, paste0(any, "_pad_mdba_sexe_edat-q.csv")
  )
  stopifnot(file.exists(fitxer))

  d <- read.csv(
    fitxer,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )
  stopifnot(
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades)
  )

  numeric_valid <- grepl("^[0-9]+$", d$Valor)
  protegit <- d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""

  data.frame(
    any = any,
    registres = nrow(d),
    barris = length(unique(d$Codi_Barri)),
    aeb = length(unique(paste(d$Codi_Barri, d$AEB, sep = "|"))),
    dates_correctes = identical(
      unique(d$Data_Referencia), paste0(any, "-01-01")
    ),
    ordre_columnes_diferent = !identical(
      names(d), columnes_esperades
    ),
    valors_protegits = sum(protegit, na.rm = TRUE),
    pct_protegits = round(
      100 * sum(protegit, na.rm = TRUE) / nrow(d), 2
    ),
    valors_buits = sum(buit, na.rm = TRUE),
    altres_no_numerics = sum(
      !numeric_valid & !protegit & !buit, na.rm = TRUE
    ),
    sexes_correctes = setequal(unique(d$SEXE), c("1", "2")),
    edats_correctes = (
      all(as.character(0:20) %in% d$EDAT_Q) &&
        all(unique(d$EDAT_Q) %in% as.character(0:21))
    ),
    edat_no_consta = sum(d$EDAT_Q == "21", na.rm = TRUE),
    claus_duplicades = sum(duplicated(d[, claus]))
  )
}

# 3. Resum i validacions
qualitat_f001 <- do.call(rbind, lapply(anys, comprovar_any))

stopifnot(
  nrow(qualitat_f001) == 11L,
  identical(as.integer(qualitat_f001$any), anys),
  all(qualitat_f001$barris == 73L),
  all(qualitat_f001$aeb == 233L),
  all(qualitat_f001$dates_correctes),
  all(qualitat_f001$sexes_correctes),
  all(qualitat_f001$edats_correctes),
  sum(qualitat_f001$claus_duplicades) == 0L,
  sum(qualitat_f001$valors_buits) == 0L,
  sum(qualitat_f001$altres_no_numerics) == 0L,
  sum(qualitat_f001$registres) == 105580L,
  sum(qualitat_f001$valors_protegits) == 4181L
)

# 4. Conservar els resultats de qualitat
ruta_qualitat <- "metadades/control_qualitat_F001.csv"
write.csv(
  qualitat_f001, ruta_qualitat,
  row.names = FALSE, fileEncoding = "UTF-8"
)

# Les notes existents no es reescriuen: es revisen editorialment.
ruta_notes <- "metadades/notes_qualitat_F001.md"
if (!file.exists(ruta_notes)) {
  notes <- c(
    "# Control de qualitat - F001",
    "",
    "Font: Open Data BCN. Període: 2015-2025.",
    "",
    "## Resultats",
    "- 11 anualitats, 73 barris i 233 AEB per any.",
    "- Dates, codis i claus comprovats; sense duplicats.",
    "- EDAT_Q = 21: No consta (2016-2018), segons pad_dimensions.",
    "- L'ordre de les columnes canvia el 2025.",
    "- El símbol .. és un valor protegit, no un zero.",
    "",
    "## Pendent",
    "- Completesa de combinacions i impacte dels valors protegits.",
    "- Comparabilitat geomètrica temporal (vegeu DAT-02.5)."
  )
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

# 5. Resum final
cat("\nCONTROL DE QUALITAT F001\n")
print(qualitat_f001, row.names = FALSE)
cat("Registres:", sum(qualitat_f001$registres), "\n")
cat("Valors protegits:", sum(qualitat_f001$valors_protegits), "\n")
cat("Duplicats:", sum(qualitat_f001$claus_duplicades), "\n")
cat("Taula creada:", file.exists(ruta_qualitat), "\n")
cat("Notes disponibles:", file.exists(ruta_notes), "\n")

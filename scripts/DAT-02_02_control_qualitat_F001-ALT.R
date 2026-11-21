# ==========================================
# DAT-02.2 - Control de qualitat de F001-ALT
# Font: Open Data BCN
# Període d'estudi: 2015-2025
# ==========================================

# 1. Configuració de la font
anys <- 2015:2025
carpeta <- "dades/originals/F001-ALT"
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "AEB", "Valor", "SEXE", "EDAT_1"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "AEB", "SEXE", "EDAT_1"
)

# 2. Comprovar cada anualitat
comprovar_any <- function(any) {
  fitxer <- file.path(
    carpeta, paste0(any, "_pad_mdba_sexe_edat-1.csv")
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
  codis_edat <- unique(d$EDAT_1)
  edats_numeriques <- codis_edat[grepl("^[0-9]+$", codis_edat)]
  edats_altres <- codis_edat[!grepl("^[0-9]+$", codis_edat)]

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
    codis_sexe = paste(sort(unique(d$SEXE)), collapse = ", "),
    num_codis_edat = length(codis_edat),
    edat_codi_min = if (length(edats_numeriques) > 0) {
      min(as.integer(edats_numeriques))
    } else NA_integer_,
    edat_codi_max = if (length(edats_numeriques) > 0) {
      max(as.integer(edats_numeriques))
    } else NA_integer_,
    altres_codis_edat = paste(sort(edats_altres), collapse = ", "),
    edats_correctes = (
      all(as.character(0:100) %in% d$EDAT_1) &&
        all(unique(d$EDAT_1) %in% as.character(0:101))
    ),
    edat_no_consta = sum(d$EDAT_1 == "101", na.rm = TRUE),
    claus_duplicades = sum(duplicated(d[, claus]))
  )
}

# 3. Resum i validacions
qualitat_f001_alt <- do.call(rbind, lapply(anys, comprovar_any))
stopifnot(
  nrow(qualitat_f001_alt) == 11L,
  identical(as.integer(qualitat_f001_alt$any), anys),
  all(qualitat_f001_alt$barris == 73L),
  all(qualitat_f001_alt$aeb == 233L),
  all(qualitat_f001_alt$dates_correctes),
  all(qualitat_f001_alt$codis_sexe == "1, 2"),
  all(qualitat_f001_alt$edats_correctes),
  sum(qualitat_f001_alt$claus_duplicades) == 0L,
  sum(qualitat_f001_alt$valors_buits) == 0L,
  sum(qualitat_f001_alt$altres_no_numerics) == 0L,
  sum(qualitat_f001_alt$registres) == 506302L,
  sum(qualitat_f001_alt$valors_protegits) == 32423L
)

# 4. Conservar els resultats de qualitat
ruta_qualitat <- "metadades/control_qualitat_F001-ALT.csv"
write.csv(
  qualitat_f001_alt, ruta_qualitat,
  row.names = FALSE, fileEncoding = "UTF-8"
)

# Les notes existents no es reescriuen: es revisen editorialment.
ruta_notes <- "metadades/notes_qualitat_F001-ALT.md"
if (!file.exists(ruta_notes)) {
  notes <- c(
    "# Control de qualitat - F001-ALT",
    "",
    "Font: Open Data BCN. Període: 2015-2025.",
    "",
    "## Resultats",
    "- 11 anualitats, 73 barris i 233 AEB per any.",
    "- Dates, codis i claus comprovats; sense duplicats.",
    "- EDAT_1 = 0-99: edats simples.",
    "- EDAT_1 = 100: 100 anys o més.",
    "- EDAT_1 = 101: No consta (2016-2018), segons pad_dimensions.",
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
cat("\nCONTROL DE QUALITAT F001-ALT\n")
print(qualitat_f001_alt, row.names = FALSE)
cat("Registres:", sum(qualitat_f001_alt$registres), "\n")
cat("Valors protegits:", sum(qualitat_f001_alt$valors_protegits), "\n")
cat("Duplicats:", sum(qualitat_f001_alt$claus_duplicades), "\n")
cat("Taula creada:", file.exists(ruta_qualitat), "\n")
cat("Notes disponibles:", file.exists(ruta_notes), "\n")

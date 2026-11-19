# ==========================================
# DAT-02.2 - Control de qualitat de F001-ALT
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F001-ALT"

columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte",
  "Nom_Districte", "Codi_Barri",
  "Nom_Barri", "AEB", "Valor",
  "SEXE", "EDAT_1"
)

claus <- c(
  "Data_Referencia", "Codi_Districte",
  "Codi_Barri", "AEB", "SEXE", "EDAT_1"
)

comprovar_any <- function(any) {

  fitxer <- file.path(
    carpeta,
    paste0(any, "_pad_mdba_sexe_edat-1.csv")
  )

  d <- read.csv(
    fitxer,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )

  # Comprovar els noms de les columnes
  if (!setequal(names(d), columnes_esperades) ||
      length(names(d)) != length(columnes_esperades)) {
    stop("Columnes diferents a l'any ", any)
  }

  # Comprovar valors i codificacions
  numeric_valid <- grepl("^[0-9]+$", d$Valor)
  protegit <- d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""

  # Examinar els codis d'edat sense assumir-ne el rang
  codis_edat <- unique(d$EDAT_1)

  edats_numeriques <- codis_edat[
    grepl("^[0-9]+$", codis_edat)
  ]

  edats_altres <- codis_edat[
    !grepl("^[0-9]+$", codis_edat)
  ]

  data.frame(
    any = any,
    registres = nrow(d),
    barris = length(unique(d$Codi_Barri)),
    aeb = length(unique(
      paste(d$Codi_Barri, d$AEB, sep = "|")
    )),
    dates_correctes = identical(
      unique(d$Data_Referencia),
      paste0(any, "-01-01")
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
      !numeric_valid & !protegit & !buit,
      na.rm = TRUE
    ),
    codis_sexe = paste(
      sort(unique(d$SEXE)), collapse = ", "
    ),
    num_codis_edat = length(codis_edat),
    edat_codi_min = if (length(edats_numeriques) > 0) {
      min(as.integer(edats_numeriques))
    } else NA_integer_,
    edat_codi_max = if (length(edats_numeriques) > 0) {
      max(as.integer(edats_numeriques))
    } else NA_integer_,
    altres_codis_edat = paste(
      sort(edats_altres), collapse = ", "
    ),
    edats_correctes = (
      all(as.character(0:100) %in% d$EDAT_1) &&
        all(unique(d$EDAT_1) %in% as.character(0:101))
    ),
    edat_no_consta = sum(
      d$EDAT_1 == "101", na.rm = TRUE
    ),
    claus_duplicades = sum(
      duplicated(d[, claus])
    )
  )
}

# Aplicar la comprovació a tots els anys
qualitat_f001_alt <- do.call(
  rbind,
  lapply(anys, comprovar_any)
)

# Mostrar el resum complet
print(qualitat_f001_alt, row.names = FALSE)

# Resum de les incidències
cat("\nRESUM DE COMPROVACIONS\n")
cat("Total registres:",
    sum(qualitat_f001_alt$registres), "\n")
cat("Total valors protegits:",
    sum(qualitat_f001_alt$valors_protegits), "\n")
cat("Total claus duplicades:",
    sum(qualitat_f001_alt$claus_duplicades), "\n")
cat("Anys amb dates incorrectes:",
    sum(!qualitat_f001_alt$dates_correctes), "\n")
cat("Anys amb altres valors no numèrics:",
    sum(qualitat_f001_alt$altres_no_numerics > 0), "\n")
cat("Anys amb codis d'edat incorrectes:",
    sum(!qualitat_f001_alt$edats_correctes), "\n")
cat("Registres amb edat No consta:",
    sum(qualitat_f001_alt$edat_no_consta), "\n")


# ==========================================
# DAT-02.2a - Documentació de qualitat F001-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Comprovar el registre de procedència
ruta_registre <- "metadades/registre_procedencia_F001-ALT.csv"

stopifnot(file.exists(ruta_registre))

registre_guardat <- read.csv(
  ruta_registre,
  stringsAsFactors = FALSE
)

stopifnot(
  nrow(registre_guardat) == 11,
  identical(as.integer(registre_guardat$any), 2015:2025),
  all(file.exists(registre_guardat$ruta_local)),
  identical(
    registre_guardat$md5,
    unname(tools::md5sum(registre_guardat$ruta_local))
  )
)

# 2. Comprovar els resultats de qualitat
stopifnot(
  nrow(qualitat_f001_alt) == 11,
  identical(as.integer(qualitat_f001_alt$any), 2015:2025),
  all(qualitat_f001_alt$dates_correctes),
  all(qualitat_f001_alt$codis_sexe == "1, 2"),
  all(qualitat_f001_alt$edats_correctes),
  sum(qualitat_f001_alt$claus_duplicades) == 0,
  sum(qualitat_f001_alt$valors_buits) == 0,
  sum(qualitat_f001_alt$altres_no_numerics) == 0
)

# 3. Desar el resum de qualitat
ruta_qualitat <- "metadades/control_qualitat_F001-ALT.csv"

write.csv(
  qualitat_f001_alt,
  ruta_qualitat,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 4. Documentar les particularitats
ruta_notes <- "metadades/notes_qualitat_F001-ALT.md"

if (!file.exists(ruta_notes)) {

  notes <- c(
    "# Control de qualitat - F001-ALT",
    "",
    "Font: Open Data BCN.",
    "Periode: 2015-2025.",
    "",
    "## Resultats",
    "",
    "- 11 fitxers anuals.",
    "- 73 barris i 233 AEB observats per any.",
    "- Cap clau duplicada.",
    "- Dates de referencia correctes.",
    "- Codificacions de sexe i edat validades.",
    "- L'ordre de les columnes canvia el 2025.",
    "",
    "## Particularitats",
    "",
    "- EDAT_1 = 0-99: edat en anys.",
    "- EDAT_1 = 100: 100 anys o mes.",
    "- EDAT_1 = 101: No consta, segons pad_dimensions.",
    "- El codi 101 apareix el 2016, 2017 i 2018.",
    "- S'han observat 3 registres amb edat No consta.",
    "- Els valors protegits (..) no equivalen a zeros.",
    "- Es conservaran els originals sense modificacions.",
    "",
    "## Comprovacions pendents",
    "",
    "- Comparabilitat territorial i delimitacions dels AEB.",
    "- Tractament dels valors protegits en els indicadors.",
    "- Verificacio de la completitud de les combinacions.",
    "- Contrast amb la font principal F001."
  )

  writeLines(
    notes,
    ruta_notes,
    useBytes = TRUE
  )
}

# 5. Verificació final
cat("\nDOCUMENTACIÓ F001-ALT\n")

cat("Registre de procedència:",
    file.exists(ruta_registre), "\n")

cat("Control de qualitat:",
    file.exists(ruta_qualitat), "\n")

cat("Notes metodològiques:",
    file.exists(ruta_notes), "\n")

cat("Registres analitzats:",
    sum(qualitat_f001_alt$registres), "\n")

cat("Valors protegits:",
    sum(qualitat_f001_alt$valors_protegits), "\n")

cat("Registres amb edat No consta:",
    sum(qualitat_f001_alt$edat_no_consta), "\n")

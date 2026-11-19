# ==========================================
# DAT-02.2 - Control de qualitat de F001
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F001"

columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte",
  "Nom_Districte", "Codi_Barri",
  "Nom_Barri", "AEB", "Valor",
  "SEXE", "EDAT_Q"
)

claus <- c(
  "Data_Referencia", "Codi_Districte",
  "Codi_Barri", "AEB", "SEXE", "EDAT_Q"
)

comprovar_any <- function(any) {

  fitxer <- file.path(
    carpeta,
    paste0(any, "_pad_mdba_sexe_edat-q.csv")
  )

  d <- read.csv(
    fitxer,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )

  # Comprovar els noms de les columnes
  if (!setequal(names(d), columnes_esperades)) {
    stop("Columnes diferents a l'any ", any)
  }

  # Comprovar valors i codificacions
  numeric_valid <- grepl("^[0-9]+$", d$Valor)
  protegit <- d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""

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
    sexes_correctes = setequal(
      unique(d$SEXE), c("1", "2")
    ),
    edats_correctes = (
      all(as.character(0:20) %in% d$EDAT_Q) &&
        all(unique(d$EDAT_Q) %in% as.character(0:21))
    ),
    edat_no_consta = sum(d$EDAT_Q == "21", na.rm = TRUE),
    claus_duplicades = sum(
      duplicated(d[, claus])
    )
  )
}

# Aplicar la comprovació a tots els anys
qualitat_f001 <- do.call(
  rbind,
  lapply(anys, comprovar_any)
)

# Mostrar el resum complet
print(qualitat_f001, row.names = FALSE)

# Resum de les incidències
cat("\nRESUM DE COMPROVACIONS\n")
cat("Total registres:",
    sum(qualitat_f001$registres), "\n")
cat("Total valors protegits:",
    sum(qualitat_f001$valors_protegits), "\n")
cat("Total claus duplicades:",
    sum(qualitat_f001$claus_duplicades), "\n")
cat("Anys amb dates incorrectes:",
    sum(!qualitat_f001$dates_correctes), "\n")
cat("Anys amb codis inesperats:",
    sum(!qualitat_f001$sexes_correctes |
          !qualitat_f001$edats_correctes), "\n")


# ==========================================
# DAT-02.2a - Documentació de qualitat F001
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Comprovar el registre de procedència
ruta_registre <- "metadades/registre_procedencia_F001.csv"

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
  nrow(qualitat_f001) == 11,
  identical(as.integer(qualitat_f001$any), 2015:2025),
  all(qualitat_f001$dates_correctes),
  all(qualitat_f001$sexes_correctes),
  all(qualitat_f001$edats_correctes),
  sum(qualitat_f001$claus_duplicades) == 0
)

# 3. Desar el resum de qualitat
ruta_qualitat <- "metadades/control_qualitat_F001.csv"

write.csv(
  qualitat_f001,
  ruta_qualitat,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 4. Documentar les particularitats
ruta_notes <- "metadades/notes_qualitat_F001.md"

if (!file.exists(ruta_notes)) {

  notes <- c(
    "# Control de qualitat - F001",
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
    "- EDAT_Q = 21: No consta, segons pad_dimensions.",
    "- Apareix el 2016, 2017 i 2018: un registre per any.",
    "- Els valors protegits (..) no equivalen a zeros.",
    "- Es conservaran els originals sense modificacions.",
    "",
    "## Comprovacions pendents",
    "",
    "- Comparabilitat territorial i delimitacions dels AEB.",
    "- Tractament dels valors protegits en els indicadors.",
    "- Verificacio de la completitud de les combinacions.",
    "- Contrast amb la font alternativa F001-ALT."
  )

  writeLines(
    notes,
    ruta_notes,
    useBytes = TRUE
  )
}

# 5. Verificació final
cat("\nDOCUMENTACIÓ F001\n")

cat("Registre de procedència:",
    file.exists(ruta_registre), "\n")

cat("Control de qualitat:",
    file.exists(ruta_qualitat), "\n")

cat("Notes metodològiques:",
    file.exists(ruta_notes), "\n")

cat("Registres analitzats:",
    sum(qualitat_f001$registres), "\n")

cat("Valors protegits:",
    sum(qualitat_f001$valors_protegits), "\n")

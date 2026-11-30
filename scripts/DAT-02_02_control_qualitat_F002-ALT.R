# ==========================================
# DAT-02.2 - Control de qualitat de F002-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F002-ALT"
ruta_registre <- "metadades/registre_procedencia_F002-ALT.csv"
noms <- paste0(anys, "_pad_mdb_niv-educa-esta_edat-q_sexe.csv")
rutes <- file.path(carpeta, noms)
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "Valor", "NIV_EDUCA_esta",
  "EDAT_Q", "SEXE"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "NIV_EDUCA_esta", "EDAT_Q", "SEXE"
)
codis_educacio <- as.character(1:6)
codis_edat <- as.character(0:21)

# 1. Verificar el registre i els originals
stopifnot(file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "any", "fitxer", "url", "ruta_local", "md5"
  )),
  identical(registre$id_font, rep("F002-ALT", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(file.exists(rutes)),
  identical(unname(as.character(tools::md5sum(rutes))), registre$md5)
)

# 2. Comprovar cada anualitat
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_pad_mdb_niv-educa-esta_edat-q_sexe.csv")
  )
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    setequal(names(d), columnes_esperades),
    length(names(d)) == length(columnes_esperades)
  )

  numeric_valid <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
  protegit <- !is.na(d$Valor) & d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""
  altres <- !numeric_valid & !protegit & !buit
  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))

  # No es pressuposa que tots els grups d'edat siguin presents
  stopifnot(
    setequal(unique(d$SEXE), c("1", "2")),
    all(d$NIV_EDUCA_esta %in% codis_educacio),
    all(d$EDAT_Q %in% codis_edat)
  )

  # Base observada: barri x edat x sexe; no s'imputen combinacions
  grups <- unique(d[c(
    "Codi_Districte", "Codi_Barri", "EDAT_Q", "SEXE"
  )])

  qualitat <- data.frame(
    any = any,
    registres = nrow(d),
    barris = length(unique(d$Codi_Barri)),
    districtes = length(unique(d$Codi_Districte)),
    grups_observats = nrow(grups),
    edats_observades = length(unique(d$EDAT_Q)),
    dates_correctes = identical(
      unique(d$Data_Referencia), sprintf("%d-01-01", any)
    ),
    ordre_columnes_diferent = !identical(
      names(d), columnes_esperades
    ),
    valors_protegits = sum(protegit),
    pct_protegits = round(100 * sum(protegit) / nrow(d), 2),
    valors_zero = sum(d$Valor == "0", na.rm = TRUE),
    valors_buits = sum(buit),
    altres_no_numerics = sum(altres),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(d[claus])),
    edat_no_consta = sum(d$EDAT_Q == "21"),
    codis_educacio = paste(sort(unique(d$NIV_EDUCA_esta)), collapse = ", "),
    codis_edat = paste(sort(as.integer(unique(d$EDAT_Q))), collapse = ", "),
    codis_sexe = paste(sort(unique(d$SEXE)), collapse = ", "),
    altres_simbols = paste(sort(unique(d$Valor[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )

  categories <- do.call(rbind, lapply(codis_educacio, function(codi) {
    z <- d[d$NIV_EDUCA_esta == codi, , drop = FALSE]
    data.frame(
      any = any,
      educacio = codi,
      grups_observats = nrow(grups),
      registres = nrow(z),
      protegits = sum(z$Valor == "..", na.rm = TRUE),
      absents = nrow(grups) - nrow(z),
      stringsAsFactors = FALSE
    )
  }))

  stopifnot(
    all(categories$absents >= 0L),
    sum(categories$registres) == nrow(d),
    sum(categories$protegits) == sum(protegit)
  )
  list(qualitat = qualitat, categories = categories)
}

# 3. Consolidar i validar els resultats
resultats <- lapply(anys, comprovar_any)
qualitat_f002_alt <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f002_alt <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f002_alt) <- NULL
rownames(categories_f002_alt) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F002-ALT\n")
print(qualitat_f002_alt[c(
  "any", "registres", "barris", "districtes", "grups_observats",
  "edats_observades", "dates_correctes", "ordre_columnes_diferent",
  "valors_protegits", "valors_zero", "valors_buits",
  "altres_no_numerics", "claus_buides", "claus_duplicades"
)], row.names = FALSE)

cat("\nCODIS EDUCATIUS I EDATS PER ANY\n")
print(qualitat_f002_alt[c(
  "any", "codis_educacio", "codis_edat", "edat_no_consta",
  "altres_simbols"
)], row.names = FALSE, right = FALSE)

cat("\nDISPONIBILITAT PER CATEGORIA EDUCATIVA\n")
print(categories_f002_alt, row.names = FALSE)

stopifnot(
  identical(qualitat_f002_alt$any, anys),
  nrow(categories_f002_alt) == length(anys) * length(codis_educacio),
  all(qualitat_f002_alt$barris == 73L),
  all(qualitat_f002_alt$districtes == 10L),
  all(qualitat_f002_alt$dates_correctes),
  !any(qualitat_f002_alt$ordre_columnes_diferent),
  all(qualitat_f002_alt$claus_buides == 0L),
  all(qualitat_f002_alt$claus_duplicades == 0L),
  all(qualitat_f002_alt$valors_buits == 0L),
  all(qualitat_f002_alt$altres_no_numerics == 0L),
  sum(categories_f002_alt$registres) == sum(qualitat_f002_alt$registres),
  sum(categories_f002_alt$protegits) ==
    sum(qualitat_f002_alt$valors_protegits)
)

cat("\nRESUM DE COMPROVACIONS F002-ALT\n")
cat("Registres analitzats:", sum(qualitat_f002_alt$registres), "\n")
cat("Valors protegits:", sum(qualitat_f002_alt$valors_protegits), "\n")
cat("Combinacions absents de la base observada:",
    sum(categories_f002_alt$absents), "\n")
cat("Claus duplicades:", sum(qualitat_f002_alt$claus_duplicades), "\n")
cat("MD5 verificats:", length(anys), "de", length(anys), "\n")
cat("No s'han imputat valors ni modificat els originals.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F002-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 4. Conservar els resultats sense sobreescriure'n versions diferents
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
ruta_qualitat <- "metadades/control_qualitat_F002-ALT.csv"
ruta_categories <- "metadades/disponibilitat_categories_F002-ALT.csv"
escriure_csv(qualitat_f002_alt, ruta_qualitat)
escriure_csv(categories_f002_alt, ruta_categories)

# 5. Notes generades a partir dels resultats verificats
notes <- c(
  "# Control de qualitat - F002-ALT",
  "",
  "Font: Open Data BCN. Període: 2015-2025.",
  "Població de 16 anys i més per titulació acadèmica, edat quinquennal i sexe.",
  "",
  "## Estructura i codificació",
  "",
  "- Escala territorial: barri (codis de districte i barri).",
  "- NIV_EDUCA_esta: codis 1-6, com a F002; significats segons el diccionari de la font.",
  "- SEXE: codis 1 i 2.",
  "- EDAT_Q: codis quinquennals 0-20; 21 es tracta separadament com a No consta.",
  "- El conjunt de població de 16 anys i més no implica la presència de tots els codis d'edat.",
  "",
  "## Resultats del control",
  "",
  paste0("- ", sum(qualitat_f002_alt$registres),
         " registres publicats; ", sum(qualitat_f002_alt$valors_protegits),
         " valors protegits (..)."),
  paste0("- ", sum(categories_f002_alt$absents),
         " combinacions educatives absents respecte dels grups barri-edat-sexe observats."),
  paste0("- ", sum(qualitat_f002_alt$edat_no_consta),
         " registres amb EDAT_Q = 21."),
  "- No hi ha claus duplicades, valors buits ni altres símbols no numèrics.",
  "- Els valors protegits i les combinacions absents no equivalen a zero.",
  "- Les combinacions absents no inclouen grups barri-edat-sexe absents de totes les categories.",
  "- No s'ha verificat encara la comparabilitat entre F002 i F002-ALT.",
  "- No s'han imputat valors ni modificat els fitxers originals.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F002-ALT.csv",
  "- metadades/disponibilitat_categories_F002-ALT.csv",
  "- metadades/registre_procedencia_F002-ALT.csv"
)
ruta_notes <- "metadades/notes_qualitat_F002-ALT.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F002-ALT\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat per categoria:", ruta_categories, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

# ==========================================
# DAT-02.2 - Control de qualitat de F004-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F004-ALT"
ruta_registre <- "metadades/registre_procedencia_F004-ALT.csv"
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "Valor", "LLOC_NAIX_CONTINENT", "EDAT_Q", "SEXE"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "LLOC_NAIX_CONTINENT", "EDAT_Q", "SEXE"
)
codis_continent <- c(as.character(1:5), "999")
edats_habituals <- as.character(0:20)

# 1. Verificar el registre i la integritat dels originals
stopifnot(file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
noms <- paste0(anys, "_pad_mdb_lloc-naix-continent_edat-q_sexe.csv")
rutes <- file.path(carpeta, noms)
stopifnot(
  identical(registre$any, as.character(anys)),
  identical(registre$id_font, rep("F004-ALT", length(anys))),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(file.exists(rutes)),
  identical(unname(as.character(tools::md5sum(rutes))), registre$md5)
)

# 2. Diagnosticar cada anualitat, sense relectures
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_pad_mdb_lloc-naix-continent_edat-q_sexe.csv")
  )
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades),
    setequal(unique(d$LLOC_NAIX_CONTINENT), codis_continent),
    setequal(unique(d$SEXE), c("1", "2")),
    all(d$EDAT_Q %in% c(edats_habituals, "21"))
  )

  numeric_valid <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
  protegit <- !is.na(d$Valor) & d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""
  altres <- !numeric_valid & !protegit & !buit
  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))
  no_consta <- d$EDAT_Q == "21"

  qualitat <- data.frame(
    any = any,
    registres = nrow(d),
    barris = length(unique(d$Codi_Barri)),
    districtes = length(unique(d$Codi_Districte)),
    dates_correctes = identical(
      unique(d$Data_Referencia), sprintf("%d-01-01", any)
    ),
    ordre_columnes_diferent = !identical(names(d), columnes_esperades),
    valors_protegits = sum(protegit),
    pct_protegits = round(100 * sum(protegit) / nrow(d), 2),
    valors_zero = sum(d$Valor == "0", na.rm = TRUE),
    valors_buits = sum(buit),
    altres_no_numerics = sum(altres),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(d[claus])),
    edat_no_consta = sum(no_consta),
    edat_no_consta_protegits = sum(protegit & no_consta),
    codis_continent = paste(sort(unique(d$LLOC_NAIX_CONTINENT)), collapse = ", "),
    codis_edat = paste(sort(unique(d$EDAT_Q)), collapse = ", "),
    codis_sexe = paste(sort(unique(d$SEXE)), collapse = ", "),
    altres_simbols = paste(sort(unique(d$Valor[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )

  # Les combinacions esperades només inclouen EDAT_Q = 0:20.
  habituals <- d[!no_consta, , drop = FALSE]
  categories <- do.call(rbind, lapply(codis_continent, function(codi) {
    z <- habituals[habituals$LLOC_NAIX_CONTINENT == codi, , drop = FALSE]
    data.frame(
      any = any, continent = codi, registres = nrow(z),
      protegits = sum(z$Valor == ".."),
      absents = 73L * 2L * 21L - nrow(z),
      barris = length(unique(z$Codi_Barri)),
      stringsAsFactors = FALSE
    )
  }))
  stopifnot(
    all(categories$absents >= 0L),
    sum(categories$registres) + sum(no_consta) == nrow(d),
    sum(categories$protegits) + sum(protegit & no_consta) == sum(protegit)
  )
  list(qualitat = qualitat, categories = categories)
}

resultats <- lapply(anys, comprovar_any)
qualitat_f004_alt <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f004_alt <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f004_alt) <- NULL
rownames(categories_f004_alt) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F004-ALT\n")
print(qualitat_f004_alt[c(
  "any", "registres", "barris", "districtes", "dates_correctes",
  "ordre_columnes_diferent", "valors_protegits", "pct_protegits",
  "valors_zero", "valors_buits", "altres_no_numerics",
  "claus_buides", "claus_duplicades"
)], row.names = FALSE)

cat("\nCODIS DE CONTINENT, EDAT I SEXE PER ANY\n")
print(qualitat_f004_alt[c(
  "any", "codis_continent", "codis_edat", "codis_sexe", "altres_simbols"
)], row.names = FALSE, right = FALSE)

# 3. Completitud de les categories i registres d'edat No consta
resum_categories <- aggregate(
  cbind(registres, protegits, absents) ~ continent,
  categories_f004_alt, sum
)
cat("\nCOMPLETITUD PER CONTINENT F004-ALT (2015-2025)\n")
print(resum_categories, row.names = FALSE)

cat("\nREGISTRES D'EDAT NO CONSTA\n")
print(qualitat_f004_alt[c("any", "edat_no_consta")], row.names = FALSE)

cat("\nCATEGORIA 999 PER ANY\n")
print(subset(categories_f004_alt, continent == "999")[c(
  "any", "continent", "registres", "protegits", "absents"
)], row.names = FALSE)

# 4. Controls finals; cap imputació ni transformació dels originals
stopifnot(
  identical(qualitat_f004_alt$any, anys),
  nrow(categories_f004_alt) == 6L * length(anys),
  all(qualitat_f004_alt$barris == 73L),
  all(qualitat_f004_alt$districtes == 10L),
  all(qualitat_f004_alt$dates_correctes),
  !any(qualitat_f004_alt$ordre_columnes_diferent),
  all(qualitat_f004_alt$codis_continent == "1, 2, 3, 4, 5, 999"),
  all(qualitat_f004_alt$codis_sexe == "1, 2"),
  all(qualitat_f004_alt$claus_buides == 0L),
  all(qualitat_f004_alt$claus_duplicades == 0L),
  all(qualitat_f004_alt$valors_buits == 0L),
  all(qualitat_f004_alt$altres_no_numerics == 0L),
  sum(qualitat_f004_alt$registres) == 123651L,
  sum(qualitat_f004_alt$valors_protegits) == 30469L,
  sum(categories_f004_alt$absents) == 78708L,
  sum(qualitat_f004_alt$edat_no_consta) == 3L,
  sum(qualitat_f004_alt$edat_no_consta_protegits) == 3L,
  sum(categories_f004_alt$registres) == 123648L,
  sum(categories_f004_alt$protegits) == 30466L,
  sum(categories_f004_alt$registres) + 3L == 123651L,
  sum(categories_f004_alt$protegits) +
    sum(qualitat_f004_alt$edat_no_consta_protegits) == 30469L
)

cat("\nRESUM DE COMPROVACIONS F004-ALT\n")
cat("Registres analitzats:", sum(qualitat_f004_alt$registres), "\n")
cat("Valors protegits:", sum(qualitat_f004_alt$valors_protegits), "\n")
cat("Combinacions absents (EDAT_Q 0:20):", sum(categories_f004_alt$absents), "\n")
cat("Registres d'edat No consta:", sum(qualitat_f004_alt$edat_no_consta),"\n (3 protegits)\n")
cat("Claus duplicades:", sum(qualitat_f004_alt$claus_duplicades), "\n")
cat("MD5 originals verificats:", length(anys), "de", length(anys), "\n")
cat("Registre de procedència modificat: NO\n")
cat("Diagnòstic completat i validat; no s'han imputat valors.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F004-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 5. Desar metadades sense sobreescriure resultats diferents
escriure_csv <- function(dades, ruta) {
  if (file.exists(ruta)) {
    anterior <- read.csv(ruta, check.names = FALSE)
    if (!isTRUE(all.equal(anterior, dades, check.attributes = FALSE))) {
      stop("El fitxer existent és diferent: ", ruta)
    }
  } else {
    write.csv(dades, ruta, row.names = FALSE, fileEncoding = "UTF-8")
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F004-ALT.csv"
ruta_categories <- "metadades/disponibilitat_categories_F004-ALT.csv"
escriure_csv(qualitat_f004_alt, ruta_qualitat)
escriure_csv(categories_f004_alt, ruta_categories)

# 6. Documentar codis, incidències i limitacions
notes <- c(
  "# Control de qualitat - F004-ALT",
  "",
  "Font: Open Data BCN. Període: 2015-2025.",
  "Població per continent de naixement, edat quinquennal i sexe, a escala de barri.",
  "",
  "## Codis de continent de naixement (diccionari oficial)",
  "",
  "- 1: Àfrica.",
  "- 2: Amèrica.",
  "- 3: Àsia.",
  "- 4: Europa (inclou Espanya).",
  "- 5: Oceania.",
  "- 999: No consta.",
  "- SEXE: 1 = dona; 2 = home.",
  "- EDAT_Q: 0-20 = grups quinquennals; 21 = No consta.",
  "",
  "## Diagnòstic de qualitat",
  "",
  paste0("- ", sum(qualitat_f004_alt$registres), " registres publicats; ",
         sum(qualitat_f004_alt$valors_protegits), " valors protegits (..)."),
  paste0("- ", sum(categories_f004_alt$absents),
         " combinacions absents de la graella 73 barris x 2 sexes x 21 edats x 6 continents x 11 anys."),
  "- Tres registres d'EDAT_Q=21 (2016, 2017 i 2018), protegits i exclosos de la graella habitual.",
  "- Sense claus duplicades, valors buits ni altres codis de valor no numèrics.",
  "- La categoria 999 (No consta) concentra 30442 combinacions absents.",
  "- La categoria 4 (Europa, inclosa Espanya) té 889 valors protegits.",
  "- La categoria 5 (Oceania) té 28556 combinacions absents i 4823 valors protegits.",
  "- Els valors protegits i les combinacions absents no equivalen a zero.",
  "- No s'han reconstruït cel·les protegides ni imputat dades.",
  "- Europa inclou Espanya: no es pot interpretar directament com a Europa estrangera.",
  "- La comparabilitat de les geometries territorials i de les categories es revisarà a DAT-04.",
  "- Verificar la viabilitat dels numeradors per grup d'edat i sexe abans d'IND-01.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F004-ALT.csv",
  "- metadades/disponibilitat_categories_F004-ALT.csv",
  "- metadades/registre_procedencia_F004-ALT.csv"
)
ruta_notes <- "metadades/notes_qualitat_F004-ALT.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F004-ALT\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat per categoria:", ruta_categories, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

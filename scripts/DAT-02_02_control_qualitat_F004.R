# ==========================================
# DAT-02.2 - Control de qualitat de F004
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F004"
ruta_registre <- "metadades/registre_procedencia_F004.csv"
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "Valor", "LLOC_NAIX", "EDAT_Q", "SEXE"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "LLOC_NAIX", "EDAT_Q", "SEXE"
)
codis_naixement <- as.character(1:6)
edats_habituals <- as.character(0:20)

# 1. Verificar el registre i la integritat dels originals
stopifnot(file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
noms <- paste0(anys, "_pad_mdb_lloc-naix_edat-q_sexe.csv")
rutes <- file.path(carpeta, noms)
stopifnot(
  identical(registre$any, as.character(anys)),
  identical(registre$id_font, rep("F004", length(anys))),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(file.exists(rutes)),
  identical(unname(as.character(tools::md5sum(rutes))), registre$md5)
)

# 2. Diagnosticar cada anualitat, sense relectures
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_pad_mdb_lloc-naix_edat-q_sexe.csv")
  )
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades),
    setequal(unique(d$LLOC_NAIX), codis_naixement),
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
    codis_lloc_naix = paste(sort(unique(d$LLOC_NAIX)), collapse = ", "),
    codis_edat = paste(sort(unique(d$EDAT_Q)), collapse = ", "),
    codis_sexe = paste(sort(unique(d$SEXE)), collapse = ", "),
    altres_simbols = paste(sort(unique(d$Valor[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )

  # Les combinacions esperades només inclouen EDAT_Q = 0:20.
  habituals <- d[!no_consta, , drop = FALSE]
  categories <- do.call(rbind, lapply(codis_naixement, function(codi) {
    z <- habituals[habituals$LLOC_NAIX == codi, , drop = FALSE]
    data.frame(
      any = any, lloc_naix = codi, registres = nrow(z),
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
qualitat_f004 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f004 <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f004) <- NULL
rownames(categories_f004) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F004\n")
print(qualitat_f004[c(
  "any", "registres", "barris", "districtes", "dates_correctes",
  "ordre_columnes_diferent", "valors_protegits", "pct_protegits",
  "valors_zero", "valors_buits", "altres_no_numerics",
  "claus_buides", "claus_duplicades"
)], row.names = FALSE)

cat("\nCODIS DE LLOC DE NAIXEMENT, EDAT I SEXE PER ANY\n")
print(qualitat_f004[c(
  "any", "codis_lloc_naix", "codis_edat", "codis_sexe", "altres_simbols"
)], row.names = FALSE, right = FALSE)

# 3. Completitud de les categories i registres d'edat No consta
resum_categories <- aggregate(
  cbind(registres, protegits, absents) ~ lloc_naix,
  categories_f004, sum
)
cat("\nCOMPLETITUD PER LLOC DE NAIXEMENT F004 (2015-2025)\n")
print(resum_categories, row.names = FALSE)

cat("\nREGISTRES D'EDAT NO CONSTA\n")
print(qualitat_f004[c("any", "edat_no_consta")], row.names = FALSE)

cat("\nCATEGORIA 6 PER ANY\n")
print(subset(categories_f004, lloc_naix == "6")[c(
  "any", "lloc_naix", "registres", "protegits", "absents"
)], row.names = FALSE)

# 4. Controls finals; cap imputació ni transformació dels originals
stopifnot(
  identical(qualitat_f004$any, anys),
  nrow(categories_f004) == 6L * length(anys),
  all(qualitat_f004$barris == 73L),
  all(qualitat_f004$districtes == 10L),
  all(qualitat_f004$dates_correctes),
  !any(qualitat_f004$ordre_columnes_diferent),
  all(qualitat_f004$claus_buides == 0L),
  all(qualitat_f004$claus_duplicades == 0L),
  all(qualitat_f004$valors_buits == 0L),
  all(qualitat_f004$altres_no_numerics == 0L),
  sum(qualitat_f004$registres) == 159237L,
  sum(qualitat_f004$valors_protegits) == 24176L,
  sum(categories_f004$absents) == 43122L,
  sum(qualitat_f004$edat_no_consta) == 3L,
  sum(categories_f004$registres) + 3L == 159237L,
  sum(categories_f004$protegits) +
    sum(qualitat_f004$edat_no_consta_protegits) == 24176L
)

cat("\nRESUM DE COMPROVACIONS F004\n")
cat("Registres analitzats:", sum(qualitat_f004$registres), "\n")
cat("Valors protegits:", sum(qualitat_f004$valors_protegits), "\n")
cat("Combinacions absents (EDAT_Q 0:20):", sum(categories_f004$absents), "\n")
cat("Registres d'edat No consta:", sum(qualitat_f004$edat_no_consta), "\n")
cat("Claus duplicades:", sum(qualitat_f004$claus_duplicades), "\n")
cat("MD5 originals verificats:", length(anys), "de", length(anys), "\n")
cat("Registre de procedència modificat: NO\n")
cat("Diagnòstic completat i validat; no s'han imputat valors.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F004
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
ruta_qualitat <- "metadades/control_qualitat_F004.csv"
ruta_categories <- "metadades/disponibilitat_categories_F004.csv"
escriure_csv(qualitat_f004, ruta_qualitat)
escriure_csv(categories_f004, ruta_categories)

# 6. Documentar codis, incidències i limitacions
notes <- c(
  "# Control de qualitat - F004",
  "",
  "Font: Open Data BCN. Període: 2015-2025.",
  "Població per lloc de naixement, edat quinquennal i sexe, a escala de barri.",
  "",
  "## Codis de lloc de naixement (diccionari oficial)",
  "",
  "- 1: Barcelona ciutat.",
  "- 2: Resta de Catalunya.",
  "- 3: Resta d'Espanya.",
  "- 4: Resta de la Unió Europea.",
  "- 5: Resta del món.",
  "- 6: No consta.",
  "- SEXE: 1 = dona; 2 = home.",
  "- EDAT_Q: 0-20 = grups quinquennals; 21 = No consta.",
  "",
  "## Diagnòstic de qualitat",
  "",
  paste0("- ", sum(qualitat_f004$registres), " registres publicats; ",
         sum(qualitat_f004$valors_protegits), " valors protegits (..)."),
  paste0("- ", sum(categories_f004$absents),
         " combinacions absents de la graella 73 barris x 2 sexes x 21 edats x 6 llocs x 11 anys."),
  "- Tres registres d'EDAT_Q=21 (2016, 2017 i 2018), exclosos de la graella habitual.",
  "- Sense claus duplicades, valors buits ni altres codis de valor no numèrics.",
  "- La categoria 6 (No consta) concentra 30442 combinacions absents.",
  "- La categoria 4 (Resta de la Unió Europea) té 8355 valors protegits.",
  "- Els valors protegits i les combinacions absents no equivalen a zero.",
  "- No s'han reconstruït cel·les protegides ni imputat dades.",
  "- Verificar la comparabilitat temporal de Resta de la Unió Europea (composició de la UE).",
  "- Verificar la viabilitat dels numeradors per grup d'edat i sexe abans d'IND-01.",
  "- La comparabilitat de les geometries territorials correspon a DAT-04.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F004.csv",
  "- metadades/disponibilitat_categories_F004.csv",
  "- metadades/registre_procedencia_F004.csv"
)
ruta_notes <- "metadades/notes_qualitat_F004.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F004\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat per categoria:", ruta_categories, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

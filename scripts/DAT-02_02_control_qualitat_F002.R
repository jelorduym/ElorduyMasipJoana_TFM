# ==========================================
# DAT-02.2 - Control de qualitat de F002
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F002"
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "AEB", "Seccio_Censal",
  "Valor", "NIV_EDUCA_esta", "SEXE"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "AEB", "Seccio_Censal", "NIV_EDUCA_esta", "SEXE"
)

# 1. Comprovar cada anualitat i les categories educatives
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_pad_mdbas_niv-educa-esta_sexe.csv")
  )
  stopifnot(file.exists(ruta))

  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades)
  )

  numeric_valid <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
  protegit <- !is.na(d$Valor) & d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""
  altres <- !numeric_valid & !protegit & !buit
  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))
  seccions <- length(unique(paste(
    d$Codi_Districte, d$Seccio_Censal, sep = "|"
  )))
  stopifnot(
    setequal(unique(d$SEXE), c("1", "2")),
    setequal(unique(d$NIV_EDUCA_esta), as.character(1:6))
  )

  qualitat <- data.frame(
    any = any,
    registres = nrow(d),
    seccions = seccions,
    aeb = length(unique(paste(d$Codi_Barri, d$AEB, sep = "|"))),
    barris = length(unique(d$Codi_Barri)),
    districtes = length(unique(d$Codi_Districte)),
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
    codis_sexe = paste(sort(unique(d$SEXE)), collapse = ", "),
    codis_educacio = paste(
      sort(unique(d$NIV_EDUCA_esta)), collapse = ", "
    ),
    altres_simbols = paste(sort(unique(d$Valor[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )

  categories <- do.call(rbind, lapply(as.character(1:6), function(codi) {
    z <- d[d$NIV_EDUCA_esta == codi, , drop = FALSE]
    data.frame(
      any = any, educacio = codi, registres = nrow(z),
      protegits = sum(z$Valor == "..", na.rm = TRUE),
      absents = 2L * seccions - nrow(z),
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

# 2. Resum anual, sense tornar a llegir els fitxers
resultats <- lapply(anys, comprovar_any)
qualitat_f002 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f002 <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f002) <- NULL
rownames(categories_f002) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F002\n")
print(qualitat_f002[c(
  "any", "registres", "seccions", "aeb", "barris", "districtes",
  "dates_correctes", "ordre_columnes_diferent", "valors_protegits",
  "pct_protegits", "valors_zero", "valors_buits",
  "altres_no_numerics", "claus_buides", "claus_duplicades"
)], row.names = FALSE)

cat("\nCODIS DE SEXE I EDUCACIO PER ANY\n")
print(qualitat_f002[c(
  "any", "codis_sexe", "codis_educacio", "altres_simbols"
)], row.names = FALSE, right = FALSE)

# 3. Diagnòstic de les combinacions absents i protegides
cat("\nCATEGORIES EDUCATIVES AMB INCIDENCIES F002\n")
incidencies <- subset(
  categories_f002, protegits > 0L | absents > 0L
)
print(incidencies, row.names = FALSE)

cat("\nCATEGORIES 3, 4 I 5: COBERTURA 2015-2025\n")
completes_345 <- subset(categories_f002, educacio %in% c("3", "4", "5"))
cat("Combinacions absents:", sum(completes_345$absents), "\n")
cat("Valors protegits:", sum(completes_345$protegits), "\n")
cat("Registres verificats:", sum(completes_345$registres), "\n")

# 4. Controls finals de coherència
stopifnot(
  identical(qualitat_f002$any, anys),
  nrow(categories_f002) == length(anys) * 6L,
  all(qualitat_f002$seccions == 1068L),
  all(qualitat_f002$aeb == 233L),
  all(qualitat_f002$barris == 73L),
  all(qualitat_f002$districtes == 10L),
  all(qualitat_f002$dates_correctes),
  !any(qualitat_f002$ordre_columnes_diferent),
  all(qualitat_f002$claus_buides == 0L),
  all(qualitat_f002$claus_duplicades == 0L),
  all(qualitat_f002$valors_buits == 0L),
  all(qualitat_f002$altres_no_numerics == 0L),
  sum(categories_f002$registres) == sum(qualitat_f002$registres),
  sum(categories_f002$protegits) == sum(qualitat_f002$valors_protegits)
)

cat("\nRESUM DE COMPROVACIONS F002\n")
cat("Registres analitzats:", sum(qualitat_f002$registres), "\n")
cat("Valors protegits:", sum(qualitat_f002$valors_protegits), "\n")
cat("Combinacions absents:", sum(categories_f002$absents), "\n")
cat("Claus duplicades:", sum(qualitat_f002$claus_duplicades), "\n")
cat("Diagnòstic completat i validat; no s'han imputat valors.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F002
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 5. Verificar la procedència abans de desar metadades
ruta_registre <- "metadades/registre_procedencia_F002.csv"
stopifnot(file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(registre$any, as.character(anys)),
  all(file.exists(registre$ruta_local)),
  identical(
    unname(as.character(tools::md5sum(registre$ruta_local))),
    registre$md5
  )
)

# 6. Desar resultats sense sobreescriure continguts diferents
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
ruta_qualitat <- "metadades/control_qualitat_F002.csv"
ruta_categories <- "metadades/disponibilitat_categories_F002.csv"
escriure_csv(qualitat_f002, ruta_qualitat)
escriure_csv(categories_f002, ruta_categories)

# 7. Documentar el significat de les categories i les limitacions
notes <- c(
  "# Control de qualitat - F002",
  "",
  "Font: Open Data BCN. Període: 2015-2025.",
  "Població de 16 anys i més per titulació acadèmica i sexe.",
  "",
  "## Codis educatius (diccionari de la font)",
  "",
  "- 1: Sense estudis.",
  "- 2: Estudis primaris, certificat d'escolaritat, EGB.",
  "- 3: Batxillerat elemental, graduat escolar, ESO, FPI.",
  "- 4: Batxillerat superior, BUP, COU, FPII, CFGM grau mitjà.",
  "- 5: Estudis universitaris, CFGS grau superior.",
  "- 6: No consta.",
  "- SEXE: 1 = dona; 2 = home.",
  "",
  "## Diagnòstic de qualitat",
  "",
  paste0("- ", sum(qualitat_f002$registres),
         " registres publicats i ", sum(qualitat_f002$valors_protegits),
         " valors protegits (..)."),
  "- 11 anualitats; 1068 seccions, 233 AEB, 73 barris i 10 districtes per any.",
  "- Sense claus duplicades, buits ni altres codis de valor no numèrics.",
  "- Les categories 3, 4 i 5 no tenen supressions ni combinacions absents.",
  "- La categoria 2 té cinc registres protegits (2015, 2018-2021).",
  "- Les categories 1 i 6 concentren la incompletitud.",
  "- El 2023, la categoria 6 té 168 registres protegits i 3 absents.",
  "- El 2024, la categoria 6 té 739 registres protegits i 1397 absents.",
  "- El 2025, la categoria 6 té 1476 protegits i 605 absents.",
  "- No s'ha verificat la causa del canvi de disponibilitat de 2024-2025.",
  "- Els valors protegits i les combinacions absents no equivalen a zero.",
  "- La disponibilitat de la categoria 5 no garanteix un denominador 16+ vàlid.",
  "- Cal verificar la comparabilitat semàntica i territorial abans dels indicadors.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F002.csv",
  "- metadades/disponibilitat_categories_F002.csv",
  "- metadades/registre_procedencia_F002.csv"
)
ruta_notes <- "metadades/notes_qualitat_F002.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE),
    notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F002\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat per categoria:", ruta_categories, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

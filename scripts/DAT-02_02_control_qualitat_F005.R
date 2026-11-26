# ==========================================
# DAT-02.2 - Control de qualitat de F005
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F005"
ruta_registre <- "metadades/registre_procedencia_F005.csv"
noms <- paste0(anys, "_pad_dom_mdbas_tipus-domicili.csv")
rutes <- file.path(carpeta, noms)
columnes_esperades <- c(
  "Data_Referencia", "Codi_Districte", "Nom_Districte",
  "Codi_Barri", "Nom_Barri", "AEB", "Seccio_Censal",
  "Valor", "TIPUS_DOMICILI"
)
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "AEB", "Seccio_Censal", "TIPUS_DOMICILI"
)
codis_tipus <- as.character(1:12)

# 1. Verificar la procedència i la integritat dels fitxers originals
stopifnot(file.exists(ruta_registre), all(file.exists(rutes)))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "any", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("F005", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(grepl("^https://", registre$url)),
  identical(
    unname(as.character(tools::md5sum(rutes))),
    registre$md5
  )
)

# 2. Revisar l'estructura, la cobertura territorial i els valors
comprovar_any <- function(any) {
  ruta <- file.path(
    carpeta, paste0(any, "_pad_dom_mdbas_tipus-domicili.csv")
  )
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades),
    setequal(unique(d$TIPUS_DOMICILI), codis_tipus)
  )

  numeric_valid <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
  protegit <- !is.na(d$Valor) & d$Valor == ".."
  buit <- is.na(d$Valor) | trimws(d$Valor) == ""
  altres <- !numeric_valid & !protegit & !buit
  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))

  # Les seccions s'identifiquen per districte + secció,
  # i les AEB per barri + AEB, sense assumir codis globals únics.
  unitats_aeb <- unique(d[c("Codi_Barri", "AEB")])
  unitats_seccio <- unique(d[c("Codi_Districte", "Seccio_Censal")])
  relacio_seccio_barri <- unique(d[c(
    "Codi_Districte", "Seccio_Censal", "Codi_Barri"
  )])
  seccions_multibarri <- sum(duplicated(
    relacio_seccio_barri[c("Codi_Districte", "Seccio_Censal")]
  ))

  qualitat <- data.frame(
    any = any,
    registres = nrow(d),
    seccions = nrow(unitats_seccio),
    aeb = nrow(unitats_aeb),
    barris = length(unique(d$Codi_Barri)),
    districtes = length(unique(d$Codi_Districte)),
    seccions_multibarri = seccions_multibarri,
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
    codis_tipus = paste(sort(unique(d$TIPUS_DOMICILI)), collapse = ", "),
    altres_simbols = paste(sort(unique(d$Valor[altres])), collapse = ", "),
    stringsAsFactors = FALSE
  )

  # Graella de referència: cada secció observada x 12 categories.
  # Es verifica que cada secció-tipus és única. No es pressuposa
  # que l'absència d'un registre equivalgui a un domicili zero.
  categories <- do.call(rbind, lapply(codis_tipus, function(codi) {
    z <- d[d$TIPUS_DOMICILI == codi, , drop = FALSE]
    seccions_tipus <- nrow(unique(z[c(
      "Codi_Districte", "Seccio_Censal"
    )]))
    stopifnot(seccions_tipus == nrow(z))
    data.frame(
      any = any,
      tipus_domicili = codi,
      registres = nrow(z),
      protegits = sum(z$Valor == "..", na.rm = TRUE),
      zeros = sum(z$Valor == "0", na.rm = TRUE),
      absents = nrow(unitats_seccio) - seccions_tipus,
      seccions = seccions_tipus,
      aeb = nrow(unique(z[c("Codi_Barri", "AEB")])),
      barris = length(unique(z$Codi_Barri)),
      stringsAsFactors = FALSE
    )
  }))

  stopifnot(
    all(categories$absents >= 0L),
    sum(categories$registres) == nrow(d),
    sum(categories$protegits) == sum(protegit),
    sum(categories$absents) + nrow(d) ==
      length(codis_tipus) * nrow(unitats_seccio)
  )

  list(qualitat = qualitat, categories = categories)
}

resultats <- lapply(anys, comprovar_any)
qualitat_f005 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f005 <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f005) <- NULL
rownames(categories_f005) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F005\n")
print(qualitat_f005[c(
  "any", "registres", "seccions", "aeb", "barris", "districtes",
  "seccions_multibarri", "dates_correctes", "ordre_columnes_diferent",
  "valors_protegits", "pct_protegits", "valors_zero",
  "valors_buits", "altres_no_numerics", "claus_buides",
  "claus_duplicades"
)], row.names = FALSE)

cat("\nCODIS DE TIPUS DE DOMICILI PER ANY\n")
print(qualitat_f005[c(
  "any", "codis_tipus", "altres_simbols"
)], row.names = FALSE, right = FALSE)

cat("\nDISPONIBILITAT PER TIPUS DE DOMICILI (2015-2025)\n")
resum_categories <- aggregate(
  cbind(registres, protegits, zeros, absents) ~ tipus_domicili,
  categories_f005, sum
)
resum_categories$anys_presents <- as.integer(table(
  factor(categories_f005$tipus_domicili, levels = resum_categories$tipus_domicili)
))
print(resum_categories, row.names = FALSE)

cat("\nDISPONIBILITAT PER TIPUS DE DOMICILI: 2015 I 2025\n")
print(subset(categories_f005, any %in% c(2015, 2025)), row.names = FALSE)

cat("\nCATEGORIA 10 PER ANY\n")
print(subset(categories_f005, tipus_domicili == "10")[c(
  "any", "tipus_domicili", "registres", "absents", "seccions", "barris"
)], row.names = FALSE)

# 3. Controls finals; cap imputació ni modificació de fitxers
stopifnot(
  identical(qualitat_f005$any, anys),
  nrow(categories_f005) == length(anys) * length(codis_tipus),
  all(qualitat_f005$seccions == 1068L),
  all(qualitat_f005$aeb == 233L),
  all(qualitat_f005$barris == 73L),
  all(qualitat_f005$districtes == 10L),
  all(qualitat_f005$seccions_multibarri == 0L),
  all(qualitat_f005$dates_correctes),
  !any(qualitat_f005$ordre_columnes_diferent),
  all(qualitat_f005$claus_buides == 0L),
  all(qualitat_f005$claus_duplicades == 0L),
  all(qualitat_f005$valors_buits == 0L),
  all(qualitat_f005$altres_no_numerics == 0L),
  all(qualitat_f005$valors_protegits == 0L),
  all(qualitat_f005$valors_zero == 0L),
  sum(qualitat_f005$registres) == 140164L,
  sum(categories_f005$absents) == 812L,
  sum(categories_f005$registres) + sum(categories_f005$absents) ==
    1068L * 12L * length(anys),
  all(categories_f005$absents[categories_f005$tipus_domicili != "10"] == 0L),
  sum(categories_f005$absents[categories_f005$tipus_domicili == "10"]) == 812L
)

cat("\nRESUM DE COMPROVACIONS F005\n")
cat("Registres analitzats:", sum(qualitat_f005$registres), "\n")
cat("Valors protegits:", sum(qualitat_f005$valors_protegits), "\n")
cat("Registres amb valor zero:", sum(qualitat_f005$valors_zero), "\n")
cat("Combinacions absents:", sum(categories_f005$absents), "\n")
cat("Absents de la categoria 10:", sum(
  categories_f005$absents[categories_f005$tipus_domicili == "10"]
), "\n")
cat("Claus duplicades:", sum(qualitat_f005$claus_duplicades), "\n")
cat("MD5 originals verificats:", length(anys), "de", length(anys), "\n")
cat("Registre de procedència modificat: NO\n")
cat("Diagnòstic completat i validat; no s'han imputat valors.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat F005
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

# 4. Desar metadades sense sobreescriure resultats diferents
escriure_csv <- function(dades, ruta) {
  if (file.exists(ruta)) {
    anterior <- read.csv(
      ruta, check.names = FALSE, fileEncoding = "UTF-8-BOM"
    )
    if (!isTRUE(all.equal(anterior, dades, check.attributes = FALSE))) {
      stop("El fitxer existent és diferent: ", ruta)
    }
  } else {
    write.csv(dades, ruta, row.names = FALSE, fileEncoding = "UTF-8")
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F005.csv"
ruta_categories <- "metadades/disponibilitat_categories_F005.csv"
escriure_csv(qualitat_f005, ruta_qualitat)
escriure_csv(categories_f005, ruta_categories)

# 5. Documentar les categories oficials i les limitacions
notes <- c(
  "# Control de qualitat - F005",
  "",
  "Font: Open Data BCN. Període: 2015-2025.",
  "Domicilis per estructura del domicili, secció censal, AEB, barri i districte.",
  "",
  "## Codis TIPUS_DOMICILI (diccionari oficial)",
  "",
  "- 1: Una dona de 18 a 64 anys.",
  "- 2: Un home de 18 a 64 anys.",
  "- 3: Una dona de 65 anys i més.",
  "- 4: Un home de 65 anys i més.",
  "- 5: Dues persones de 18 a 64 anys.",
  "- 6: Dues persones de 65 anys i més.",
  "- 7: Dues persones: una de 18-64 anys i l'altra de 65 i més.",
  "- 8: Dues persones o més totes majors de 18 anys.",
  "- 9: Dues persones o més: una dona de 18 anys i més amb altres menors de 18 anys.",
  "- 10: Dues persones o més: un home de 18 anys i més amb altres menors de 18 anys.",
  "- 11: Tres persones o més: dues de 18 anys i més i la resta menors de 18 anys.",
  "- 12: Altres domicilis amb una o més persones menors de 18 anys.",
  "",
  "## Diagnòstic de qualitat",
  "",
  paste0("- ", sum(qualitat_f005$registres), " registres publicats en 11 anualitats."),
  "- 1068 seccions censals, 233 AEB, 73 barris i 10 districtes observats cada any.",
  "- Sense valors protegits (..), zeros publicats, buits ni claus duplicades.",
  paste0("- ", sum(categories_f005$absents),
         " combinacions absents de la graella 1068 seccions x 12 tipus x 11 anys."),
  "- Totes les absències corresponen al codi 10; 2015 en té 77 i 2025 en té 59.",
  "- Absència de registre no equival necessàriament a zero; no s'imputen absències.",
  "- El codi 8 pot solapar-se literalment amb els codis 5-7: verificar l'exclusivitat de les categories abans de sumar-les.",
  "- Seccions multibarri dins de cada anualitat: 0 segons la clau districte + secció.",
  "- La constància dels recomptes territorials no acredita l'estabilitat de les delimitacions; revisar-ho a DAT-04.",
  "- Un domicili no és una persona; verificar denominadors i interpretació abans d'IND-01.",
  "- Els originals i el registre de procedència no s'han modificat.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_F005.csv",
  "- metadades/disponibilitat_categories_F005.csv",
  "- metadades/registre_procedencia_F005.csv"
)
ruta_notes <- "metadades/notes_qualitat_F005.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F005\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Disponibilitat per categoria:", ruta_categories, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades correctament.\n")

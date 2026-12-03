# ==========================================
# DAT-02.2 - Control de qualitat de F016
# Font: Open Data BCN - Cens de locals en planta baixa
# Edicions: 2014, 2016, 2019, 2022 i 2024
# ==========================================

edicions <- c(2014L, 2016L, 2019L, 2022L, 2024L)
noms <- c(
  "2014_CENS_ACTIVITATS_COMERCIALS.csv",
  "2016_CENS_LOCALS_PlantaBaixa.csv",
  "2019_CensComercialBCN_Detall.csv",
  "2022_CensComercialBCN.csv",
  "2024_CensComercial_BCN.csv"
)
rutes <- file.path("dades/originals/F016", noms)
ruta_registre <- "metadades/registre_procedencia_F016.csv"

# 1. Verificar el registre i la integritat dels cinc originals
stopifnot(file.exists(ruta_registre), all(file.exists(rutes)))
registre <- read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  na.strings = character(), check.names = FALSE,
  stringsAsFactors = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "edicio", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == length(edicions),
  identical(registre$id_font, rep("F016", length(edicions))),
  identical(registre$edicio, as.character(edicions)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  identical(tolower(registre$md5),
            tolower(unname(as.character(tools::md5sum(rutes)))))
)

# 2. Funcions de lectura i identificacio de camps (sense harmonitzar)
buit <- function(x) is.na(x) | !nzchar(trimws(x))
normalitzar <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  tolower(gsub("[^a-zA-Z0-9]", "", x))
}
identificar <- function(camps, candidats, patro = NULL) {
  n <- normalitzar(camps)
  idx <- match(normalitzar(candidats), n)
  idx <- idx[!is.na(idx)]
  if (length(idx)) return(camps[idx[1L]])
  if (!is.null(patro)) {
    idx <- grep(patro, n, perl = TRUE)
    if (length(idx)) return(camps[idx[1L]])
  }
  NA_character_
}

# La lectura no pressuposa un unic esquema; els codis es mantenen com a text.
llegir_original <- function(ruta) {
  llegir <- function(codificacio) read.csv(
    ruta, colClasses = "character", fileEncoding = codificacio,
    na.strings = character(), check.names = FALSE,
    stringsAsFactors = FALSE, quote = "\"", comment.char = ""
  )
  d <- tryCatch(llegir("UTF-8-BOM"), error = function(e) e)
  codificacio <- "UTF-8-BOM"
  if (inherits(d, "error")) {
    d <- tryCatch(llegir("latin1"), error = function(e) e)
    codificacio <- "latin1"
  }
  if (inherits(d, "error")) {
    stop("No es pot llegir el CSV ", basename(ruta), ": ",
         conditionMessage(d))
  }
  if (nrow(d) == 0L || anyDuplicated(names(d))) {
    stop("CSV sense registres o amb noms de camps duplicats: ", basename(ruta))
  }
  list(dades = d, codificacio = codificacio)
}

id_previst <- c("", "ID_BCN", "ID_Bcn_2019", "ID_Global", "ID_Global")
# Recomptes de referencia de l'exploracio previa; no son llindars de validacio.
recompte_referencia <- c(NA_integer_, 78033L, 80554L, 66088L, 68024L)

comprovar_edicio <- function(i) {
  lectura <- llegir_original(rutes[i])
  d <- lectura$dades
  nc <- names(d)
  edicio <- edicions[i]

  camp_id <- if (nzchar(id_previst[i])) {
    identificar(nc, id_previst[i])
  } else NA_character_
  camp_districte <- identificar(
    nc, c("CDISTRI", "Codi_Districte", "Codi_Districte_2016",
          "Codi_Districte_2022", "C_Districte", "ID_Districte"),
    "^(codi|cod|id|c)?distr(icte|i|ict)([0-9]{4})?$"
  )
  camp_barri <- identificar(
    nc, c("CBARRI", "Codi_Barri", "Codi_Barri_2016",
          "Codi_Barri_2022", "C_Barri", "ID_Barri"),
    "^(codi|cod|id|c)?barri([0-9]{4})?$"
  )
  camp_seccio <- identificar(
    nc, c("Seccio_Censal", "Seccio_Censal_2022", "Codi_Seccio_Censal",
          "Seccio", "C_Seccio"),
    "^(codi|cod|id|c)?seccio(censal)?([0-9]{4})?$"
  )
  camp_any <- identificar(nc, c("Any", "Anyo", "Year"))

  calcular_nivell <- function(camp, pare = NA_character_) {
    if (is.na(camp)) return(NA_integer_)
    idx <- !buit(d[[camp]])
    cols <- camp
    if (!is.na(pare)) {
      idx <- idx & !buit(d[[pare]])
      cols <- c(pare, camp)
    }
    nrow(unique(d[idx, cols, drop = FALSE]))
  }

  cel_buides <- vapply(d, function(x) sum(buit(x)), integer(1))
  diferents <- vapply(d, function(x) length(unique(x[!buit(x)])), integer(1))
  camps <- data.frame(
    edicio = edicio,
    posicio = seq_along(nc),
    camp = nc,
    valors_buits = unname(cel_buides),
    valors_distints_no_buits = unname(diferents),
    stringsAsFactors = FALSE
  )

  # Recompte dels valors de classificacions identificables, no de noms
  # comercials, adreces ni identificadors particulars de cada local.
  n_norm <- normalitzar(nc)
  es_categoria <- n_norm %in% c(
    "bcn1", "bcn2", "bcn3", "nprincip", "nsector", "ngrupact", "nact",
    "nomsituacio", "situacio", "estatlocal", "nomestatlocal"
  ) | grepl("^nom(principalactivitat|sectoractivitat|grupactivitat|activitat)",
            n_norm)
  camps_categoria <- nc[es_categoria & diferents <= 600L]
  categories <- lapply(camps_categoria, function(camp) {
    x <- trimws(d[[camp]])
    x[buit(x)] <- "(buit)"
    t <- table(x, useNA = "no")
    data.frame(
      edicio = edicio, camp = camp,
      categoria = names(t), registres = as.integer(t),
      stringsAsFactors = FALSE
    )
  })
  categories <- if (length(categories)) do.call(rbind, categories) else NULL

  id_buits <- if (is.na(camp_id)) NA_integer_ else sum(buit(d[[camp_id]]))
  id_duplicats <- if (is.na(camp_id)) NA_integer_ else {
    x <- d[[camp_id]][!buit(d[[camp_id]])]
    sum(duplicated(x))
  }
  territorials_buits <- if (is.na(camp_districte) || is.na(camp_barri)) {
    NA_integer_
  } else {
    sum(buit(d[[camp_districte]]) | buit(d[[camp_barri]]))
  }
  anys_discrepants <- if (is.na(camp_any)) NA_integer_ else {
    sum(buit(d[[camp_any]]) | trimws(d[[camp_any]]) != as.character(edicio))
  }
  candidats_coord <- nc[grepl(
    "^(x|y|lat|lon|long|latitud|longitud|x_ed50|y_ed50)$",
    tolower(nc)
  )]

  qualitat <- data.frame(
    edicio = edicio,
    fitxer = noms[i],
    registres = nrow(d),
    registres_referencia = recompte_referencia[i],
    recompte_referencia_coincident = if (is.na(recompte_referencia[i]))
      NA else nrow(d) == recompte_referencia[i],
    camps = ncol(d),
    codificacio_lectura = lectura$codificacio,
    camp_id = camp_id,
    id_buits = id_buits,
    id_duplicats = id_duplicats,
    files_duplicades = sum(duplicated(d)),
    camp_districte = camp_districte,
    districtes = calcular_nivell(camp_districte),
    camp_barri = camp_barri,
    barris = calcular_nivell(camp_barri, camp_districte),
    camp_seccio = camp_seccio,
    seccions = calcular_nivell(camp_seccio, camp_districte),
    codis_districte_barri_buits = territorials_buits,
    camp_any = camp_any,
    anys_discrepants = anys_discrepants,
    camps_sense_valors = sum(cel_buides == nrow(d)),
    cel_les_buides = sum(cel_buides),
    camps_classificacio = length(camps_categoria),
    camps_coordenades = paste(candidats_coord, collapse = "; "),
    stringsAsFactors = FALSE
  )
  list(qualitat = qualitat, camps = camps, categories = categories)
}

# 3. Executar els controls de les cinc edicions i mostrar el resultat
resultats <- lapply(seq_along(edicions), comprovar_edicio)
qualitat_f016 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
camps_f016 <- do.call(rbind, lapply(resultats, `[[`, "camps"))
cats <- Filter(Negate(is.null), lapply(resultats, `[[`, "categories"))
categories_f016 <- if (length(cats)) do.call(rbind, cats) else {
  data.frame(edicio = integer(), camp = character(),
             categoria = character(), registres = integer())
}
rownames(qualitat_f016) <- NULL
rownames(camps_f016) <- NULL
rownames(categories_f016) <- NULL
stopifnot(
  identical(qualitat_f016$edicio, edicions),
  all(qualitat_f016$registres > 0L),
  all(qualitat_f016$camps > 0L),
  all(qualitat_f016$cel_les_buides >= 0L),
  all(qualitat_f016$files_duplicades >= 0L)
)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F016\n")
print(qualitat_f016[c(
  "edicio", "registres", "registres_referencia",
  "recompte_referencia_coincident", "camps", "districtes", "barris",
  "seccions", "id_buits", "id_duplicats", "files_duplicades",
  "codis_districte_barri_buits", "camps_sense_valors", "cel_les_buides"
)], row.names = FALSE)
cat("\nCAMPS IDENTIFICATS PER EDICIO\n")
print(qualitat_f016[c(
  "edicio", "camp_id", "camp_districte", "camp_barri", "camp_seccio",
  "camp_any", "anys_discrepants", "camps_classificacio", "codificacio_lectura"
)], row.names = FALSE, right = FALSE)
cat("\nCLASSIFICACIONS DOCUMENTADES\n")
if (nrow(categories_f016)) {
  recompte_cats <- aggregate(
    categories_f016$categoria,
    list(edicio = categories_f016$edicio, camp = categories_f016$camp),
    FUN = length
  )
  names(recompte_cats)[3] <- "categories_observades"
  print(recompte_cats, row.names = FALSE, right = FALSE)
} else {
  cat("No s'han identificat camps de classificacio amb els patrons definits.\n")
}
cat("\nRESUM DE COMPROVACIONS F016\n")
cat("Registres analitzats:", sum(qualitat_f016$registres), "\n")
cat("Files duplicades (suma per edicio):",
    sum(qualitat_f016$files_duplicades), "\n")
cat("MD5 verificats:", length(edicions), "de", length(edicions), "\n")
cat("Originals conservats sense modificacions.\n")

# ==========================================
# DAT-02.2a - Documentacio de qualitat F016
# Font: Open Data BCN - Cens de locals en planta baixa
# Edicions: 2014, 2016, 2019, 2022 i 2024
# ==========================================

# 4. Crear els fitxers derivats sense reescriure versions diferents
escriure_csv <- function(dades, ruta) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal), add = TRUE)
  write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta)) {
    if (!identical(
      readLines(ruta, encoding = "UTF-8", warn = FALSE),
      readLines(temporal, encoding = "UTF-8", warn = FALSE)
    )) stop("El fitxer de metadades existent difereix: ", ruta)
  } else if (!file.copy(temporal, ruta)) {
    stop("No s'ha pogut crear: ", ruta)
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F016.csv"
ruta_camps <- "metadades/camps_F016.csv"
ruta_categories <- "metadades/categories_F016.csv"
escriure_csv(qualitat_f016, ruta_qualitat)
escriure_csv(camps_f016, ruta_camps)
escriure_csv(categories_f016, ruta_categories)

# 5. Documentar incidencies observades i limitacions metodologiques
fmt <- function(x) ifelse(is.na(x), "no verificable", as.character(x))
linies_edicio <- vapply(seq_len(nrow(qualitat_f016)), function(i) {
  x <- qualitat_f016[i, ]
  paste0("- ", x$edicio, ": ", x$registres, " registres; ", x$camps,
         " camps; districtes=", fmt(x$districtes),
         ", barris=", fmt(x$barris),
         ", seccions=", fmt(x$seccions),
         "; identificador=", fmt(x$camp_id),
         "; duplicats d'identificador=", fmt(x$id_duplicats),
         "; files identiques=", x$files_duplicades, ".")
}, character(1))

notes <- c(
  "# Control de qualitat - F016",
  "",
  "Font: Open Data BCN - Cens de locals en planta baixa destinats a activitat economica.",
  "Edicions originals: 2014, 2016, 2019, 2022 i 2024 (5 CSV).",
  "Periode del TFM: 2015-2025; l'edicio de 2014 es conserva com a referencia historica.",
  "",
  "## Cobertura i estructura",
  "",
  linies_edicio,
  "- Els camps i les categories s'han documentat per edicio, sense equiparar noms o universos.",
  "- Les cobertures territorials compten codis diferents quan s'han identificat camps adequats.",
  "- El valor 'no verificable' indica que el camp no s'ha identificat, no que hi hagi zero elements.",
  "",
  "## Integritat i qualitat",
  "",
  paste0("- ", sum(qualitat_f016$registres),
         " registres llegits en total i 5 MD5 coincidents amb el registre de procedencia."),
  paste0("- ", sum(qualitat_f016$files_duplicades),
         " files identiques duplicades (suma dels cinc CSV)."),
  "- Els identificadors repetits, si n'hi ha, no es tracten automaticament com a errors:",
  "  poden respondre a la unitat de registre o a diversos usos/activitats per local.",
  "- Els buits i les dades territorials no verificables queden detallats als CSV de control.",
  "- No s'han alterat els fitxers originals ni s'han imputat valors absents.",
  "",
  "## Comparabilitat i decisions pendents",
  "",
  "- 2014 es anterior a l'ambit 2015-2025 i no se n'assumeix la comparabilitat.",
  "- L'inventari inicial indica comparabilitat condicionada entre 2016 i 2019 i un",
  "  canvi de l'univers dels locals el 2022; s'haura de contrastar documentalment.",
  "- La comparacio de 2022 amb 2024 exigeix revisar equivalencies de categories.",
  "- Els recomptes de files no equivalen necessariament a locals actius ni a establiments unics.",
  "- La correspondencia de les delimitacions territorials s'avaluara en fases posteriors.",
  "- Aquest control no construeix indicadors, no harmonitza categories i no atribueix causes.",
  "",
  "## Fitxers reproduibles",
  "",
  "- metadades/registre_procedencia_F016.csv",
  "- metadades/control_qualitat_F016.csv",
  "- metadades/camps_F016.csv",
  "- metadades/categories_F016.csv"
)
ruta_notes <- "metadades/notes_qualitat_F016.md"
if (file.exists(ruta_notes)) {
  if (!identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  )) stop("El fitxer de notes existent difereix: ", ruta_notes)
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F016\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Camps documentats:", ruta_camps, "\n")
cat("Categories observades:", ruta_categories, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades; revisar incidencies si n'hi ha.\n")

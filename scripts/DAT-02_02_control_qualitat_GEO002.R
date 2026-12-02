# ==========================================
# DAT-02.2 - Control de qualitat de GEO002
# Font: Open Data BCN - Unitats administratives de Barcelona
# Període: cartografia de referència (data a verificar)
# ==========================================

# 1. Verificar el registre de procedència i els originals
for (paquet in c("sf", "jsonlite")) {
  if (!requireNamespace(paquet, quietly = TRUE)) {
    stop("Cal tenir instal·lat el paquet '", paquet, "'.")
  }
}

ruta_registre <- "metadades/registre_procedencia_GEO002.csv"
stopifnot(file.exists(ruta_registre))

registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", na.strings = character(),
  check.names = FALSE, stringsAsFactors = FALSE
)

capes <- c("Districtes", "Barris", "AEB", "Seccions_censals")
noms <- c(
  "BarcelonaCiutat_Districtes.json",
  "BarcelonaCiutat_Barris.json",
  "BarcelonaCiutat_AreesEstadistiquesBasiques.json",
  "BarcelonaCiutat_SeccionsCensals.json"
)

idx <- match(capes, registre$capa)
stopifnot(
  nrow(registre) == 4L,
  !anyNA(idx),
  identical(registre$id_font[idx], rep("GEO002", 4L)),
  identical(registre$fitxer[idx], noms),
  all(file.exists(registre$ruta_local[idx])),
  identical(
    unname(as.character(tools::md5sum(registre$ruta_local[idx]))),
    registre$md5[idx]
  )
)
registre <- registre[idx, , drop = FALSE]

# 2. Identificar claus disponibles sense pressuposar els noms dels camps
normalitzar_nom <- function(x) {
  gsub("[^a-z0-9]", "", tolower(iconv(x, to = "ASCII//TRANSLIT")))
}

cercar_camp <- function(noms_camps, alternatives) {
  idx <- match(normalitzar_nom(alternatives), normalitzar_nom(noms_camps))
  idx <- idx[!is.na(idx)]
  if (length(idx) == 0L) NA_character_ else noms_camps[idx[1]]
}

claus_per_capa <- list(
  Districtes = list(c("CODI_DISTRICTE", "DISTRICTE")),
  Barris = list(
    c("CODI_DISTRICTE", "DISTRICTE"),
    c("CODI_BARRI", "BARRI")
  ),
  AEB = list(
    c("CODI_DISTRICTE", "DISTRICTE"),
    c("CODI_BARRI", "BARRI"),
    c("AEB", "CODI_AEB")
  ),
  Seccions_censals = list(
    c("CODI_DISTRICTE", "DISTRICTE"),
    c("SECCIO_CENSAL", "SECCIO", "CODI_SECCIO")
  )
)

# Els recursos són JSON amb geometries WKT, no fitxers GeoJSON.
# Llegim geometria_etrs89 directament en EPSG:25831, sense transformar-la.
llegir_capa_wkt <- function(ruta, capa) {
  registres <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
  if (!is.list(registres) || length(registres) == 0L ||
      !all(vapply(registres, is.list, logical(1)))) {
    stop("Estructura JSON inesperada a la capa ", capa)
  }

  camps <- unique(unlist(lapply(registres, names), use.names = FALSE))
  if (!"geometria_etrs89" %in% camps) {
    stop("Falta el camp geometria_etrs89 a la capa ", capa)
  }

  extreure_camp <- function(nom) {
    vapply(registres, function(registre_json) {
      valor <- registre_json[[nom]]
      if (is.null(valor)) return(NA_character_)
      if (!is.atomic(valor) || length(valor) != 1L) {
        stop("Camp no escalar a ", capa, ": ", nom)
      }
      as.character(valor)
    }, character(1))
  }

  wkt <- extreure_camp("geometria_etrs89")
  if (anyNA(wkt) || any(!nzchar(trimws(wkt)))) {
    stop("Geometries WKT buides o absents a la capa ", capa)
  }

  geometries <- tryCatch(
    sf::st_as_sfc(wkt, crs = 25831),
    error = function(e) {
      stop("No es pot interpretar el WKT de ", capa,
           ": ", conditionMessage(e))
    }
  )

  camps_atributs <- setdiff(camps, c("geometria_etrs89", "geometria_wgs84"))
  atributs <- lapply(camps_atributs, extreure_camp)
  names(atributs) <- camps_atributs
  atributs <- as.data.frame(
    atributs, check.names = FALSE, stringsAsFactors = FALSE
  )
  sf::st_sf(atributs, geometry = geometries)
}

comprovar_capa <- function(i) {
  ruta <- registre$ruta_local[i]
  capa <- capes[i]
  fitxer_valid <- jsonlite::validate(paste(
    readLines(ruta, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  ))
  if (!fitxer_valid) stop("JSON invàlid: ", basename(ruta))

  dades <- llegir_capa_wkt(ruta, capa)
  atributs <- sf::st_drop_geometry(dades)

  camps_clau <- vapply(
    claus_per_capa[[capa]],
    function(x) cercar_camp(names(atributs), x),
    character(1)
  )
  claus_verificables <- !anyNA(camps_clau)

  claus_buides <- NA_integer_
  claus_duplicades <- NA_integer_
  if (claus_verificables) {
    valors <- lapply(atributs[camps_clau], as.character)
    claus_buides <- sum(Reduce(`|`, lapply(valors, function(x) {
      is.na(x) | trimws(x) == ""
    })))
    claus <- do.call(paste, c(lapply(valors, trimws), sep = "|"))
    claus_duplicades <- sum(duplicated(claus))
  }

  tipus <- as.character(sf::st_geometry_type(dades))
  buides <- sf::st_is_empty(dades)
  valides <- sf::st_is_valid(dades, NA_on_exception = TRUE)
  epsg <- sf::st_crs(dades)$epsg
  if (length(epsg) == 0L) epsg <- NA_integer_

  list(
    qualitat = data.frame(
      capa = capa,
      registres = nrow(dades),
      registres_referencia = c(10L, 73L, 233L, 1068L)[i],
      recompte_referencia_coincident =
        nrow(dades) == c(10L, 73L, 233L, 1068L)[i],
      camps_atributs = ncol(atributs),
      epsg = as.integer(epsg),
      tipus_geometria = paste(sort(unique(tipus)), collapse = ", "),
      geometries_no_poligonals = sum(!tipus %in% c("POLYGON", "MULTIPOLYGON")),
      geometries_buides = sum(buides, na.rm = TRUE),
      geometries_invalides = sum(!valides, na.rm = TRUE),
      geometries_no_verificables = sum(is.na(valides)),
      claus_verificables = claus_verificables,
      claus_buides = claus_buides,
      claus_duplicades = claus_duplicades,
      stringsAsFactors = FALSE
    ),
    camps = paste(names(atributs), collapse = ", "),
    claus = if (claus_verificables) {
      paste(camps_clau, collapse = " + ")
    } else {
      "No identificades completament; comprovació pendent"
    }
  )
}

# 3. Executar el control de les quatre capes
cat("DAT-02.2 - CONTROL DE QUALITAT GEO002\n")
resultats <- lapply(seq_along(capes), comprovar_capa)
qualitat_geo002 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
rownames(qualitat_geo002) <- NULL
print(qualitat_geo002, row.names = FALSE)

stopifnot(
  identical(qualitat_geo002$capa, capes),
  all(qualitat_geo002$registres > 0L)
)

cat("\nCAMPS I CLAUS IDENTIFICATS\n")
for (i in seq_along(capes)) {
  cat("\n", capes[i], "\n", sep = "")
  cat("Camps:", resultats[[i]]$camps, "\n")
  cat("Clau:", resultats[[i]]$claus, "\n")
}

cat("\nRESUM DE COMPROVACIONS GEO002\n")
cat("Capes verificades:", nrow(qualitat_geo002), "de 4\n")
cat("Geometries analitzades:", sum(qualitat_geo002$registres), "\n")
cat("Geometries buides:", sum(qualitat_geo002$geometries_buides), "\n")
cat("Geometries invalides:", sum(qualitat_geo002$geometries_invalides), "\n")
cat("Claus verificables:", sum(qualitat_geo002$claus_verificables), "de 4\n")
cat("MD5 verificats: 4 de 4\n")
cat("Originals conservats sense modificacions.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat GEO002
# Font: Open Data BCN - Unitats administratives de Barcelona
# Període: cartografia de referència (data a verificar)
# ==========================================

# 4. Desar els resultats sense reescriure'n versions diferents
escriure_csv <- function(dades, ruta) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal), add = TRUE)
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
ruta_qualitat <- "metadades/control_qualitat_GEO002.csv"
escriure_csv(qualitat_geo002, ruta_qualitat)

# 5. Documentar incidències i límits de la verificació
notes <- c(
  "# Control de qualitat - GEO002",
  "",
  "Font: Open Data BCN, conjunt `20170706-districtes-barris`.",
  "Cartografia de referència: data efectiva de vigència pendent de confirmar.",
  "",
  "## Fonts i estructura",
  "",
  "- Quatre fitxers JSON originals: districtes, barris, AEB i seccions censals.",
  "- Les geometries són WKT, no GeoJSON; lectura del camp geometria_etrs89 en EPSG:25831.",
  "- El camp geometria_wgs84 es conserva a l'original i no es transforma.",
  "- Integritat dels quatre originals comprovada amb els MD5 del registre.",
  "- Solapament d'origen amb els recursos de `cartografia_AEB`.",
  "- Les capes individuals no s'han considerat automàticament idèntiques al ZIP previ.",
  "",
  "## Resultats del control",
  "",
  paste0("- Geometries analitzades: ", sum(qualitat_geo002$registres), "."),
  paste0("- Geometries buides: ", sum(qualitat_geo002$geometries_buides), "."),
  paste0("- Geometries invalides: ", sum(qualitat_geo002$geometries_invalides), "."),
  paste0("- Claus verificables: ", sum(qualitat_geo002$claus_verificables), " de 4."),
  "- Recompte de referència utilitzat només com a contrast, no com a correcció.",
  "",
  "## Camps i claus",
  unlist(lapply(seq_along(capes), function(i) {
    c(paste0("- ", capes[i], ": camps ", resultats[[i]]$camps, "."),
      paste0("- ", capes[i], ": clau ", resultats[[i]]$claus, "."))
  }), use.names = FALSE),
  "",
  "## Comprovacions pendents",
  "",
  "- Confirmar la data efectiva de referència de cada capa.",
  "- Interpretar les incidències geomètriques, si n'hi ha.",
  "- Revisar claus no verificables amb la documentació d'atributs.",
  "- Harmonització espacial i contrast de versions a DAT-04.",
  "- No s'han modificat ni reparat les geometries originals.",
  "",
  "## Fitxers reproduïbles",
  "",
  "- metadades/control_qualitat_GEO002.csv",
  "- metadades/registre_procedencia_GEO002.csv"
)

ruta_notes <- "metadades/notes_qualitat_GEO002.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO GEO002\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades; revisar incidències si n'hi ha.\n")

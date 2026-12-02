# ==========================================
# DAT-02.2 - Control de qualitat de GEO001
# Font: Idescat i ICGC - Seccions censals
# Període: 2015-2025
# ==========================================

# 1. Verificar el registre de procedència i els originals
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Cal tenir instal·lat el paquet 'sf' a l'entorn del projecte.")
}

anys <- 2015:2025
ruta_registre <- "metadades/registre_procedencia_GEO001.csv"
stopifnot(file.exists(ruta_registre))

registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE,
  stringsAsFactors = FALSE
)

stopifnot(
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("GEO001", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$data_referencia, paste0(anys, "-01-01")),
  all(file.exists(registre$ruta_local)),
  identical(
    unname(as.character(tools::md5sum(registre$ruta_local))),
    registre$md5
  )
)

# 2. Llegir temporalment cada Shapefile i comprovar-ne els atributs
comprovar_any <- function(i) {
  any <- anys[i]
  ruta <- registre$ruta_local[i]
  temporal <- tempfile(pattern = paste0("GEO001_", any, "_"))
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)

  utils::unzip(ruta, exdir = temporal)
  shp <- list.files(
    temporal, pattern = "\\.shp$", full.names = TRUE,
    recursive = TRUE, ignore.case = TRUE
  )
  if (length(shp) != 1L) {
    stop("GEO001 ", any, ": s'espera un únic fitxer SHP; detectats: ",
         length(shp))
  }

  base <- tools::file_path_sans_ext(shp)
  stopifnot(all(file.exists(paste0(base, c(".shx", ".dbf", ".prj")))))

  dades <- sf::st_read(shp, quiet = TRUE, stringsAsFactors = FALSE)
  atributs <- sf::st_drop_geometry(dades)
  camps <- c("MUNICIPI", "DISTRICTE", "SECCIO", "MUNDISSEC")
  if (!all(camps %in% names(atributs))) {
    stop("GEO001 ", any, ": falten camps essencials: ",
         paste(setdiff(camps, names(atributs)), collapse = ", "))
  }

  atributs[camps] <- lapply(atributs[camps], as.character)
  claus_buides <- Reduce(`|`, lapply(atributs[camps], function(x) {
    is.na(x) | trimws(x) == ""
  }))
  municipi <- trimws(atributs$MUNICIPI)
  clau <- trimws(atributs$MUNDISSEC)
  codis_construits <- paste0(
    trimws(atributs$MUNICIPI),
    trimws(atributs$DISTRICTE),
    trimws(atributs$SECCIO)
  )
  es_barcelona <- !is.na(municipi) & startsWith(municipi, "08019")

  tipus <- as.character(sf::st_geometry_type(dades))
  buides <- sf::st_is_empty(dades)
  valides <- sf::st_is_valid(dades, NA_on_exception = TRUE)
  epsg <- sf::st_crs(dades)$epsg
  if (length(epsg) == 0L) epsg <- NA_integer_

  data.frame(
    any = any,
    registres = nrow(dades),
    municipis = length(unique(municipi)),
    registres_barcelona = sum(es_barcelona),
    seccions_barcelona = length(unique(clau[es_barcelona])),
    districtes_barcelona = length(unique(
      atributs$DISTRICTE[es_barcelona]
    )),
    epsg = as.integer(epsg),
    tipus_geometria = paste(sort(unique(tipus)), collapse = ", "),
    geometries_no_poligonals = sum(!tipus %in% c("POLYGON", "MULTIPOLYGON")),
    geometries_buides = sum(buides, na.rm = TRUE),
    geometries_invalides = sum(!valides, na.rm = TRUE),
    geometries_no_verificables = sum(is.na(valides)),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(clau)),
    claus_incoherents = sum(!claus_buides & clau != codis_construits),
    codis_longitud_incorrecta = sum(!claus_buides & nchar(clau) != 11L),
    stringsAsFactors = FALSE
  )
}

cat("DAT-02.2 - CONTROL DE QUALITAT GEO001\n")
qualitat_geo001 <- do.call(rbind, lapply(seq_along(anys), function(i) {
  cat("Comprovant anualitat:", anys[i], "\n")
  comprovar_any(i)
}))
rownames(qualitat_geo001) <- NULL
print(qualitat_geo001, row.names = FALSE)

# 3. Validar l'estructura bàsica sense corregir les incidències geomètriques
stopifnot(
  identical(qualitat_geo001$any, anys),
  all(qualitat_geo001$registres > 0L),
  all(qualitat_geo001$registres_barcelona > 0L),
  all(qualitat_geo001$claus_buides == 0L),
  all(qualitat_geo001$claus_duplicades == 0L)
)

cat("\nRESUM DE COMPROVACIONS GEO001\n")
cat("Anualitats analitzades:", nrow(qualitat_geo001), "\n")
cat("Geometries analitzades:", sum(qualitat_geo001$registres), "\n")
cat("Geometries buides:", sum(qualitat_geo001$geometries_buides), "\n")
cat("Geometries invalides:", sum(qualitat_geo001$geometries_invalides), "\n")
cat("Geometries no verificables:",
    sum(qualitat_geo001$geometries_no_verificables), "\n")
cat("Claus incoherents:", sum(qualitat_geo001$claus_incoherents), "\n")
cat("Claus duplicades:", sum(qualitat_geo001$claus_duplicades), "\n")
cat("MD5 verificats:", length(anys), "de", length(anys), "\n")
cat("Originals conservats sense modificacions.\n")

# ==========================================
# DAT-02.2a - Documentació de qualitat GEO001
# Font: Idescat i ICGC - Seccions censals
# Període: 2015-2025
# ==========================================

# 4. Desar resultats, sense sobreescriure versions diferents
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
ruta_qualitat <- "metadades/control_qualitat_GEO001.csv"
escriure_csv(qualitat_geo001, ruta_qualitat)

# 5. Documentar resultats i limitacions pendents
notes <- c(
  "# Control de qualitat - GEO001",
  "",
  "Font: Idescat i ICGC. Període: 2015-2025.",
  "Base anual de seccions censals de Catalunya (1 de gener).",
  "",
  "## Estructura i cobertura",
  "",
  "- Onze ZIP Shapefile originals de Catalunya, sense filtrar ni alterar.",
  "- Components SHP, SHX, DBF i PRJ verificats.",
  "- Claus territorials MUNICIPI, DISTRICTE, SECCIO i MUNDISSEC.",
  "- Barcelona identificada pel prefix municipal 08019.",
  paste0("- Seccions de Barcelona per any: ", paste(
    paste0(anys, "=", qualitat_geo001$seccions_barcelona),
    collapse = "; "), "."),
  paste0("- EPSG observats: ", paste(sort(unique(
    qualitat_geo001$epsg)), collapse = ", "), "."),
  "",
  "## Resultats del control",
  "",
  paste0("- Total geometries analitzades: ",
         sum(qualitat_geo001$registres), "."),
  paste0("- Geometries buides: ",
         sum(qualitat_geo001$geometries_buides), "."),
  paste0("- Geometries invalides: ",
         sum(qualitat_geo001$geometries_invalides), "."),
  paste0("- Geometries no verificables: ",
         sum(qualitat_geo001$geometries_no_verificables), "."),
  paste0("- Claus incoherents: ",
         sum(qualitat_geo001$claus_incoherents), "."),
  paste0("- Claus amb longitud inesperada: ",
         sum(qualitat_geo001$codis_longitud_incorrecta), "."),
  "- Claus buides i duplicades comprovades per anualitat.",
  "- Integritat dels onze ZIP contrastada amb els MD5 del registre.",
  "- Sense imputació, reparació geomètrica ni modificació dels originals.",
  "",
  "## Comprovacions pendents",
  "",
  "- Interpretar i documentar les incidències de geometria, si n'hi ha.",
  "- Estabilitat i correspondència territorial entre anualitats.",
  "- Detecció de canvis de límits i harmonització espacial a DAT-04.",
  "- Integració amb els identificadors de les fonts estadístiques.",
  "",
  "## Resultats reproduïbles",
  "",
  "- metadades/control_qualitat_GEO001.csv",
  "- metadades/registre_procedencia_GEO001.csv"
)
ruta_notes <- "metadades/notes_qualitat_GEO001.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO GEO001\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades; revisar incidències si n'hi ha.\n")

# ==========================================
# DAT-02.1 - Descàrrega de GEO002
# Font: Open Data BCN - Unitats administratives de Barcelona
# Període: cartografia de referència (data a verificar)
# ==========================================

carpeta <- "dades/originals/GEO002"
ruta_registre <- "metadades/registre_procedencia_GEO002.csv"

capes <- c("Districtes", "Barris", "AEB", "Seccions_censals")
noms <- c(
  "BarcelonaCiutat_Districtes.json",
  "BarcelonaCiutat_Barris.json",
  "BarcelonaCiutat_AreesEstadistiquesBasiques.json",
  "BarcelonaCiutat_SeccionsCensals.json"
)

# 1. Identificar els recursos oficials
if (file.exists(ruta_registre)) {
  registre <- read.csv(
    ruta_registre,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )

  stopifnot(all(c("fitxer", "url", "md5") %in% names(registre)))
  idx <- match(noms, registre$fitxer)
  stopifnot(
    nrow(registre) == length(noms),
    !anyNA(idx),
    identical(registre$fitxer[idx], noms),
    all(grepl("^https://", registre$url[idx])),
    all(grepl("^[a-f0-9]{32}$", registre$md5[idx]))
  )
  urls <- registre$url[idx]
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=20170706-districtes-barris"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  seleccio <- recursos[match(noms, recursos$name), ]

  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "JSON"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  urls <- seleccio$url
}

# 2. Descarregar els originals inexistents
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("Cal el paquet jsonlite per validar els fitxers JSON.")
}

dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
fitxers <- file.path(carpeta, noms)

for (i in seq_along(fitxers)) {
  if (file.exists(fitxers[i])) next

  temporal <- tempfile(pattern = "GEO002_", tmpdir = carpeta, fileext = ".json")
  tryCatch({
    estat <- utils::download.file(urls[i], temporal, mode = "wb", quiet = TRUE)
    if (!identical(estat, 0L) || !file.exists(temporal) ||
        is.na(file.size(temporal)) || file.size(temporal) == 0) {
      stop("Descàrrega incompleta")
    }
    if (!jsonlite::validate(paste(readLines(temporal, warn = FALSE,
                                            encoding = "UTF-8"), collapse = "\n"))) {
      stop("El recurs descarregat no és un JSON vàlid")
    }
    if (!file.rename(temporal, fitxers[i])) {
      stop("No s'ha pogut conservar el fitxer original")
    }
    cat("Descarregat:", noms[i], "\n")
  }, error = function(e) {
    unlink(temporal)
    stop("Error amb ", noms[i], ": ", conditionMessage(e))
  })
}

# 3. Verificar disponibilitat i integritat
stopifnot(all(file.exists(fitxers)))
mides <- file.info(fitxers)$size
stopifnot(all(!is.na(mides) & mides > 0))
json_valid <- vapply(fitxers, function(f) {
  jsonlite::validate(paste(readLines(f, warn = FALSE,
                                     encoding = "UTF-8"), collapse = "\n"))
}, logical(1))
stopifnot(all(json_valid))
md5 <- unname(as.character(tools::md5sum(fitxers)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

if (file.exists(ruta_registre)) {
  stopifnot(identical(md5, registre$md5[idx]))
}

# 4. Resum de comprovació
cat("\nDAT-02.1 - DESCÀRREGA GEO002\n")
print(data.frame(
  capa = capes,
  fitxer = noms,
  mida_MB = round(mides / 1024^2, 2),
  md5 = md5,
  json_valid = json_valid
), row.names = FALSE)
cat("Originals disponibles:", length(fitxers), "de", length(noms), "\n")
cat("MD5:", if (file.exists(ruta_registre))
  "coincidents amb el registre" else "calculats; registre pendent", "\n")
cat("Originals conservats sense modificacions.\n")
cat("Cobertura i referència temporal pendents de DAT-02.2.\n")

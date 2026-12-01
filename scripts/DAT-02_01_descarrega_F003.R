# ==========================================
# DAT-02.1 - Descàrrega de F003
# Font: Open Data BCN
# Període: 2015-2023
# ==========================================

anys <- 2015:2023
carpeta <- "dades/originals/F003"
ruta_registre <- "metadades/registre_procedencia_F003.csv"
noms <- paste0(anys, "_renda_disponible_llars_per_persona.csv")

# 1. Identificar els recursos del període
# Utilitzar el registre fixat si ja existeix; altrament, consultar CKAN.
if (file.exists(ruta_registre)) {
  registre <- read.csv(
    ruta_registre,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )
  stopifnot(
    identical(names(registre), c(
      "id_font", "any", "fitxer", "url", "ruta_local", "md5"
    )),
    nrow(registre) == length(anys),
    identical(registre$id_font, rep("F003", length(anys))),
    identical(registre$any, as.character(anys)),
    identical(registre$fitxer, noms),
    identical(registre$ruta_local, file.path(carpeta, noms)),
    all(grepl("^https://", registre$url)),
    all(grepl("^[a-f0-9]{32}$", registre$md5))
  )
  urls <- registre$url
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=renda-disponible-llars-bcn"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  seleccio <- recursos[
    match(noms, recursos$name),
  ]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  urls <- seleccio$url
}

# 2. Preparar carpeta i descarregar només els fitxers inexistents
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
fitxers <- file.path(carpeta, noms)

for (i in seq_along(fitxers)) {
  if (file.exists(fitxers[i])) next

  temporal <- tempfile(pattern = "F003_", tmpdir = carpeta, fileext = ".csv")
  tryCatch({
    estat <- utils::download.file(urls[i], temporal, mode = "wb", quiet = TRUE)
    if (!identical(estat, 0L) || !file.exists(temporal) ||
        is.na(file.size(temporal)) || file.size(temporal) == 0) {
      stop("Descàrrega incompleta")
    }
    if (!file.rename(temporal, fitxers[i])) {
      stop("No s'ha pogut desar el fitxer")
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
md5 <- unname(as.character(tools::md5sum(fitxers)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

# Detectar respostes HTML en lloc dels CSV originals
capcaleres <- vapply(fitxers, function(f) {
  readLines(f, n = 1L, warn = FALSE, encoding = "UTF-8")
}, character(1))
stopifnot(!any(grepl("<(!DOCTYPE|html)", capcaleres, ignore.case = TRUE)))

if (file.exists(ruta_registre)) {
  stopifnot(identical(md5, registre$md5))
}

# 4. Resum de comprovació
cat("\nDAT-02.1 - DESCÀRREGA F003\n")
print(data.frame(
  any = anys,
  fitxer = noms,
  mida_kb = round(mides / 1024, 1)
), row.names = FALSE)
cat("Fitxers disponibles:", length(fitxers), "de", length(anys), "\n")
cat("MD5:", if (file.exists(ruta_registre))
  "coincidents amb el registre" else "calculats; registre pendent", "\n")
cat("Capçalera 2015:", capcaleres[1], "\n")
cat("Capçalera 2023:", tail(capcaleres, 1), "\n")
cat("Descàrrega verificada; continguts pendents de DAT-02.2.\n")

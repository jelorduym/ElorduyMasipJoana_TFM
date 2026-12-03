# ==========================================
# DAT-02.1 - Descàrrega de F015
# Font: Open Data BCN - Locals cadastrals segons ús i destinació
# Període: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F015"
ruta_registre <- "metadades/registre_procedencia_F015.csv"
noms <- ifelse(
  anys <= 2017,
  paste0(anys, "_Loc_tip_des.csv"),
  paste0(anys, "_Locals_us_desti.csv")
)

# 1. Identificar els recursos del període
# Prioritzar el registre de procedència quan ja existeixi.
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
    nrow(registre) == length(anys),
    !anyNA(idx),
    identical(registre$fitxer[idx], noms),
    all(!is.na(registre$url[idx]) & grepl("^https://", registre$url[idx])),
    all(grepl("^[a-f0-9]{32}$", registre$md5[idx]))
  )
  urls <- registre$url[idx]
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=est-cadastre-locals-us-desti"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  idx <- match(noms, recursos$name)
  stopifnot(!anyNA(idx))
  seleccio <- recursos[idx, ]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  urls <- as.character(seleccio$url)
}

# 2. Descarregar els fitxers originals inexistents
# Els originals ja disponibles no se sobreescriuen.
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
fitxers <- file.path(carpeta, noms)

for (i in seq_along(fitxers)) {
  if (file.exists(fitxers[i])) next

  temporal <- tempfile(pattern = "F015_", tmpdir = carpeta, fileext = ".csv")
  tryCatch({
    estat <- utils::download.file(urls[i], temporal, mode = "wb", quiet = TRUE)
    if (!identical(estat, 0L) || !file.exists(temporal) ||
        is.na(file.size(temporal)) || file.size(temporal) == 0) {
      stop("Descàrrega incompleta")
    }
    primeres <- readLines(temporal, n = 1L, warn = FALSE, encoding = "UTF-8")
    if (length(primeres) != 1L || !nzchar(primeres) ||
        grepl("<(!DOCTYPE|html)", primeres, ignore.case = TRUE)) {
      stop("El recurs no sembla un CSV original")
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
md5 <- unname(as.character(tools::md5sum(fitxers)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

capcaleres <- vapply(fitxers, function(f) {
  primera <- readLines(f, n = 1L, warn = FALSE, encoding = "UTF-8")
  if (length(primera) == 1L) primera else ""
}, character(1))
stopifnot(
  all(nzchar(capcaleres)),
  !any(grepl("<(!DOCTYPE|html)", capcaleres, ignore.case = TRUE))
)
if (file.exists(ruta_registre)) {
  stopifnot(identical(md5, registre$md5[idx]))
}

# 4. Resum de comprovació
cat("\nDAT-02.1 - DESCÀRREGA F015\n")
print(data.frame(
  any = anys,
  fitxer = noms,
  mida_kb = round(mides / 1024, 1),
  md5 = md5
), row.names = FALSE)
cat("Originals disponibles:", length(fitxers), "de", length(anys), "\n")
cat("MD5:", if (file.exists(ruta_registre))
  "coincidents amb el registre" else "calculats; registre pendent", "\n")
cat("Capçalera 2015:", capcaleres[1], "\n")
cat("Capçalera 2018:", capcaleres[which(anys == 2018)], "\n")
cat("Capçalera 2025:", tail(capcaleres, 1), "\n")
cat("Originals conservats sense modificacions.\n")
cat("Continguts i comparabilitat pendents de DAT-02.2.\n")

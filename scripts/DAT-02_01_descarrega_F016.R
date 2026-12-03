# ==========================================
# DAT-02.1 - Descàrrega de F016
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
carpeta <- "dades/originals/F016"
ruta_registre <- "metadades/registre_procedencia_F016.csv"

# 1. Identificar els cinc CSV originals del catàleg
# Si ja hi ha registre, utilitzar-ne les URL i verificar-ne els MD5.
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
    nrow(registre) == length(edicions),
    !anyNA(idx),
    identical(registre$fitxer[idx], noms),
    all(!is.na(registre$url[idx]) & grepl("^https://", registre$url[idx])),
    all(grepl("^[a-fA-F0-9]{32}$", registre$md5[idx]))
  )
  urls <- registre$url[idx]
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/data/api/action/",
    "package_show?id=cens-locals-planta-baixa-act-economica"
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  idx <- match(noms, recursos$name)
  if (anyNA(idx)) {
    stop("El catàleg no conté els recursos esperats: ",
         paste(noms[is.na(idx)], collapse = ", "))
  }
  seleccio <- recursos[idx, , drop = FALSE]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(as.character(seleccio$format)) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  urls <- as.character(seleccio$url)
}

# 2. Descarregar només els originals inexistents
# Temps ampliat i reintents per a fitxers grans o connexions lentes.
# Les descàrregues parcials es descarten; els originals existents no es toquen.
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
fitxers <- file.path(carpeta, noms)

descarregar_pendents <- function() {
  timeout_anterior <- getOption("timeout")
  on.exit(options(timeout = timeout_anterior), add = TRUE)
  options(timeout = max(600, timeout_anterior))

  for (i in seq_along(fitxers)) {
    if (file.exists(fitxers[i])) next

    completat <- FALSE
    for (intent in seq_len(3L)) {
      temporal <- tempfile(pattern = "F016_", tmpdir = carpeta, fileext = ".csv")
      cat("Descarregant:", noms[i], "(intent", intent, "de 3)\n")

      estat <- tryCatch(
        suppressWarnings(utils::download.file(
          urls[i], temporal, method = "libcurl", mode = "wb", quiet = TRUE
        )),
        error = function(e) e
      )
      correcte <- !inherits(estat, "error") && identical(estat, 0L) &&
        file.exists(temporal) && !is.na(file.size(temporal)) &&
        file.size(temporal) > 0

      if (correcte) {
        primera <- readLines(temporal, n = 1L, warn = FALSE)
        if (length(primera) != 1L || !nzchar(primera) ||
            grepl("<(!DOCTYPE|html)", primera, ignore.case = TRUE)) {
          unlink(temporal)
          stop("El recurs no sembla un CSV: ", noms[i])
        }
        if (!file.rename(temporal, fitxers[i])) {
          unlink(temporal)
          stop("No s'ha pogut conservar el fitxer original: ", noms[i])
        }
        completat <- TRUE
        break
      }

      motiu <- if (inherits(estat, "error")) {
        conditionMessage(estat)
      } else {
        "descàrrega incompleta o codi de retorn no vàlid"
      }
      unlink(temporal)
      cat("Intent fallit:", motiu, "\n")
    }
    if (!completat) {
      stop("No s'ha pogut descarregar ", noms[i], " després de 3 intents.")
    }
  }
}

descarregar_pendents()

# 3. Verificar disponibilitat i integritat
stopifnot(all(file.exists(fitxers)))
mides <- file.info(fitxers)$size
stopifnot(all(!is.na(mides) & mides > 0))
md5 <- unname(as.character(tools::md5sum(fitxers)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

capcaleres <- vapply(fitxers, function(f) {
  primera <- readLines(f, n = 1L, warn = FALSE)
  if (length(primera) == 1L) primera else ""
}, character(1))
stopifnot(
  all(nzchar(capcaleres)),
  !any(grepl("<(!DOCTYPE|html)", capcaleres, ignore.case = TRUE))
)
if (file.exists(ruta_registre)) {
  stopifnot(identical(tolower(md5), tolower(registre$md5[idx])))
}

# 4. Resum d'adquisició (sense transformar els originals)
cat("\nDAT-02.1 - DESCÀRREGA F016\n")
print(data.frame(
  edicio = edicions,
  fitxer = noms,
  mida_MB = round(mides / 1024^2, 2),
  md5 = md5
), row.names = FALSE)
cat("Originals disponibles:", length(fitxers), "de", length(edicions), "\n")
cat("MD5:", if (file.exists(ruta_registre))
  "coincidents amb el registre" else "calculats; registre pendent", "\n")
cat("\nCAPÇALERES (primers 200 caràcters)\n")
for (i in seq_along(edicions)) {
  cat(edicions[i], ": ", substr(capcaleres[i], 1L, 200L),
      if (nchar(capcaleres[i]) > 200L) " [...]" else "", "\n", sep = "")
}
cat("2014: edició històrica fora de 2015-2025; comparabilitat no assumida.\n")
cat("Originals conservats sense modificacions.\n")
cat("Continguts i comparabilitat pendents de DAT-02.2.\n")

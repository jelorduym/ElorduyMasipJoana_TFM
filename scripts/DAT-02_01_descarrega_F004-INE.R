# ==========================================
# DAT-02.1 - Descàrrega de F004-INE
# Font: INE - Població per sexe i país de naixement (taula 66386)
# Període: 2021-2025 (cobertura inventariada, pendent de control)
# ==========================================

# 1. Identificar l'original oficial
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/66386.csv"
nom <- "66386.csv"
carpeta <- "dades/originals/F004-INE"
fitxer <- file.path(carpeta, nom)
ruta_registre <- "metadades/registre_procedencia_F004-INE.csv"

# 2. Descarregar només si falta l'original
# El fitxer conté diverses anualitats: no es fragmenta ni es transforma.
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

validar_csv <- function(ruta) {
  stopifnot(file.exists(ruta), !is.na(file.size(ruta)), file.size(ruta) > 0)
  capcalera <- readLines(ruta, n = 1L, warn = FALSE)
  stopifnot(
    length(capcalera) == 1L,
    nzchar(capcalera),
    !grepl("<(!DOCTYPE|html)", capcalera, ignore.case = TRUE),
    grepl(";", capcalera, fixed = TRUE)
  )
  capcalera
}

descarregar_si_cal <- function() {
  if (file.exists(fitxer)) return(invisible(NULL))

  timeout_anterior <- getOption("timeout")
  on.exit(options(timeout = timeout_anterior), add = TRUE)
  options(timeout = max(600, timeout_anterior))

  for (intent in seq_len(3L)) {
    temporal <- tempfile(pattern = "F004-INE_", tmpdir = carpeta, fileext = ".csv")
    cat("Descarregant:", nom, "(intent", intent, "de 3)\n")

    resultat <- tryCatch(
      suppressWarnings(utils::download.file(
        url, temporal, method = "libcurl", mode = "wb", quiet = TRUE
      )),
      error = function(e) e
    )

    complet <- !inherits(resultat, "error") && identical(resultat, 0L) &&
      file.exists(temporal) && !is.na(file.size(temporal)) &&
      file.size(temporal) > 0

    if (complet) {
      estructura <- tryCatch(validar_csv(temporal), error = function(e) e)
      if (inherits(estructura, "error")) {
        unlink(temporal)
        stop("La resposta no és el CSV esperat: ", conditionMessage(estructura))
      }
      if (!file.rename(temporal, fitxer)) {
        unlink(temporal)
        stop("No s'ha pogut conservar l'original: ", nom)
      }
      return(invisible(NULL))
    }

    motiu <- if (inherits(resultat, "error")) {
      conditionMessage(resultat)
    } else {
      "descàrrega incompleta o codi de retorn no vàlid"
    }
    unlink(temporal)
    cat("Intent fallit:", motiu, "\n")
  }
  stop("No s'ha pogut descarregar ", nom, " després de 3 intents.")
}

descarregar_si_cal()

# 3. Verificar disponibilitat i integritat
capcalera <- validar_csv(fitxer)
mida <- file.info(fitxer)$size
md5 <- unname(as.character(tools::md5sum(fitxer)))
stopifnot(grepl("^[a-f0-9]{32}$", md5))

if (file.exists(ruta_registre)) {
  registre <- read.csv(
    ruta_registre,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )
  stopifnot(
    all(c("id_font", "fitxer", "url", "ruta_local", "md5") %in%
          names(registre)),
    nrow(registre) == 1L,
    identical(registre$id_font, "F004-INE"),
    identical(registre$fitxer, nom),
    identical(registre$url, url),
    identical(registre$ruta_local, fitxer),
    identical(tolower(registre$md5), tolower(md5))
  )
}

# 4. Resum de descàrrega
cat("\nDAT-02.1 - DESCÀRREGA F004-INE\n")
print(data.frame(
  taula_ine = "66386",
  fitxer = nom,
  mida_MB = round(mida / 1024^2, 2),
  md5 = md5
), row.names = FALSE)
cat("Original disponible: 1 de 1\n")
cat("Capçalera (primers 250 caràcters):",
    substr(capcalera, 1L, 250L), "\n")
cat("Període previst: 2021-2025; cobertura per verificar a DAT-02.2.\n")
cat("Format original: CSV separat per punt i coma, sense filtres territorials.\n")
cat("Registre de procedència:", if (file.exists(ruta_registre))
  "MD5 coincident" else "pendent de DAT-02.3", "\n")
cat("Original conservat sense modificacions.\n")
cat("Continguts i comparabilitat pendents de DAT-02.2.\n")

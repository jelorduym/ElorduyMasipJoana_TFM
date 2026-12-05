# ==========================================
# DAT-02.1 - Descàrrega de F017
# Font: INE - IPC provincial, mitjanes anuals (taula 76154)
# Període del TFM: 2015-2025
# ==========================================

# 1. Identificar l'original oficial
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/76154.csv"
nom <- "76154.csv"
carpeta <- "dades/originals/F017"
fitxer <- file.path(carpeta, nom)
ruta_registre <- "metadades/registre_procedencia_F017.csv"

dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. Validar l'estructura bàsica, sense transformar l'original
validar_csv <- function(ruta) {
  stopifnot(file.exists(ruta), is.finite(file.size(ruta)), file.size(ruta) > 0)
  capcalera <- readLines(ruta, n = 1L, warn = FALSE, encoding = "latin1")
  stopifnot(
    length(capcalera) == 1L,
    nzchar(capcalera),
    !grepl("<html|<!doctype", capcalera, ignore.case = TRUE),
    length(strsplit(capcalera, ";", fixed = TRUE)[[1]]) == 5L
  )
  capcalera
}

# 3. Descarregar només si no existeix; conservar originals previs
if (!file.exists(fitxer)) {
  timeout_anterior <- getOption("timeout")
  options(timeout = max(600, timeout_anterior))
  tryCatch({
    descarregat <- FALSE
    for (intent in seq_len(3L)) {
      temporal <- tempfile(pattern = "F017_", tmpdir = carpeta, fileext = ".csv")
      cat("Descarregant:", nom, "(intent", intent, "de 3)\n")

      resultat <- tryCatch(
        suppressWarnings(utils::download.file(
          url, temporal, method = "libcurl", mode = "wb", quiet = TRUE
        )),
        error = function(e) e
      )
      correcte <- !inherits(resultat, "error") && identical(resultat, 0L) &&
        file.exists(temporal) && is.finite(file.size(temporal)) &&
        file.size(temporal) > 0

      if (correcte) {
        comprovacio <- tryCatch(validar_csv(temporal), error = function(e) e)
        correcte <- !inherits(comprovacio, "error")
        if (!correcte) {
          unlink(temporal)
          stop("La resposta no te l'estructura CSV esperada: ",
               conditionMessage(comprovacio))
        }
        if (!file.rename(temporal, fitxer)) {
          unlink(temporal)
          stop("No s'ha pogut conservar l'original ", nom)
        }
        descarregat <- TRUE
        break
      }

      motiu <- if (inherits(resultat, "error")) {
        conditionMessage(resultat)
      } else {
        "descàrrega incompleta o resposta incorrecta"
      }
      unlink(temporal)
      cat("Intent fallit:", motiu, "\n")
    }
    if (!descarregat) stop("Descàrrega de F017 fallida després de 3 intents.")
  }, finally = {
    options(timeout = timeout_anterior)
  })
}

# 4. Verificar disponibilitat i coherència amb el registre, si existeix
capcalera <- validar_csv(fitxer)
mida <- file.info(fitxer)$size
md5 <- unname(as.character(tools::md5sum(fitxer)))
stopifnot(grepl("^[a-f0-9]{32}$", md5))

if (file.exists(ruta_registre)) {
  registre <- read.csv(
    ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
    check.names = FALSE
  )
  stopifnot(
    all(c("id_font", "fitxer", "url", "ruta_local", "md5") %in%
          names(registre)),
    nrow(registre) == 1L,
    identical(registre$id_font, "F017"),
    identical(registre$fitxer, nom),
    identical(registre$url, url),
    identical(registre$ruta_local, fitxer),
    identical(tolower(registre$md5), tolower(md5))
  )
}

# 5. Resum
cat("\nDAT-02.1 - DESCÀRREGA F017\n")
print(data.frame(
  taula_ine = "76154", fitxer = nom,
  mida_KB = round(mida / 1024, 1), md5 = md5
), row.names = FALSE)
cat("Original disponible: 1 de 1\n")
cat("Capçalera:", capcalera, "\n")
cat("Font: IPC provincial, mitjanes anuals, base 2025.\n")
cat("Període del TFM 2015-2025: pendent de DAT-02.2.\n")
cat("Format original: CSV separat per punt i coma, sense filtres.\n")
cat("Registre de procedència:", if (file.exists(ruta_registre))
  "MD5 coincident" else "pendent de DAT-02.3", "\n")
cat("Original conservat sense modificacions.\n")
cat("Continguts i comparabilitat pendents de DAT-02.2.\n")

# ==========================================
# DAT-02.1 - Descàrrega de F003-ALT
# Font: INE - Atles de distribució de renda de les llars (ADRH)
# Període: 2015-2024 (sèrie publicada)
# ==========================================

# 1. Identificar l'original oficial
# Taula 30896: indicadors de renda mitjana i mediana,
# municipis, districtes i seccions censals de la província de Barcelona.
url <- "https://www.ine.es/jaxiT3/files/t/csv_bdsc/30896.csv"
nom <- "30896.csv"
carpeta <- "dades/originals/F003-ALT"
fitxer <- file.path(carpeta, nom)
ruta_registre <- "metadades/registre_procedencia_F003-ALT.csv"

# 2. Descarregar només si l'original no existeix
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(fitxer)) {
  temporal <- tempfile(
    pattern = "F003-ALT_", tmpdir = carpeta, fileext = ".csv"
  )

  tryCatch({
    estat <- utils::download.file(
      url, temporal, mode = "wb", quiet = TRUE
    )
    if (!identical(estat, 0L) || !file.exists(temporal) ||
        is.na(file.size(temporal)) || file.size(temporal) == 0) {
      stop("Descàrrega incompleta")
    }
    if (!file.rename(temporal, fitxer)) {
      stop("No s'ha pogut desar el fitxer original")
    }
    cat("Descarregat:", nom, "\n")
  }, error = function(e) {
    unlink(temporal)
    stop("Error amb ", nom, ": ", conditionMessage(e))
  })
}

# 3. Verificar disponibilitat i integritat
stopifnot(file.exists(fitxer))
mida <- file.info(fitxer)$size
stopifnot(!is.na(mida), mida > 0)

capcalera <- readLines(fitxer, n = 1L, warn = FALSE)
stopifnot(
  length(capcalera) == 1L,
  !grepl("<(!DOCTYPE|html)", capcalera, ignore.case = TRUE),
  grepl(";", capcalera, fixed = TRUE)
)

md5 <- unname(as.character(tools::md5sum(fitxer)))
stopifnot(grepl("^[a-f0-9]{32}$", md5))

# Comprovar el registre existent, si ja s'ha creat en una execució anterior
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
    identical(registre$id_font, "F003-ALT"),
    identical(registre$fitxer, nom),
    identical(registre$url, url),
    identical(registre$ruta_local, fitxer),
    identical(registre$md5, md5)
  )
}

# 4. Resum de comprovació
cat("\nDAT-02.1 - DESCÀRREGA F003-ALT\n")
print(data.frame(
  taula_ine = "30896",
  fitxer = nom,
  mida_mb = round(mida / 1024^2, 2),
  md5 = md5
), row.names = FALSE)
cat("Original disponible: 1 de 1\n")
cat("Cobertura publicada: 2015-2024 (pendent de verificar en el CSV)\n")
cat("Àmbit original: província de Barcelona; no filtrat per municipi.\n")
cat("Capçalera:", capcalera, "\n")
cat("Registre de procedència:", if (file.exists(ruta_registre))
  "MD5 coincident" else "pendent de DAT-02.3", "\n")
cat("Descàrrega verificada; continguts pendents de DAT-02.2.\n")

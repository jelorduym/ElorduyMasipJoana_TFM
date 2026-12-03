# ==========================================
# DAT-02.3 - Registre de procedència de F016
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
sortida <- "metadades/registre_procedencia_F016.csv"
rutes <- file.path(carpeta, noms)
columnes <- c("id_font", "edicio", "fitxer", "url", "ruta_local", "md5")

# 1. Comprovar els originals, sense modificar-los
stopifnot(all(file.exists(rutes)))
mides <- unname(as.numeric(file.info(rutes)$size))
stopifnot(all(!is.na(mides) & mides > 0))
md5_actual <- unname(as.character(tools::md5sum(rutes)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5_actual)))

# 2. Llegir el registre existent o consultar el catàleg CKAN
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
} else {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/data/api/action/",
    "package_show?id=cens-locals-planta-baixa-act-economica"
  )
  # Consulta robusta: l'API municipal pot superar el timeout de 60 s.
  consultar_ckan <- function(url) {
    timeout_anterior <- getOption("timeout")
    on.exit(options(timeout = timeout_anterior), add = TRUE)
    options(timeout = max(180, timeout_anterior))

    for (intent in seq_len(3L)) {
      temporal <- tempfile(pattern = "F016_ckan_", fileext = ".json")
      resposta <- tryCatch({
        estat <- suppressWarnings(utils::download.file(
          url, temporal, method = "libcurl", mode = "wb", quiet = TRUE
        ))
        if (estat != 0L || !file.exists(temporal) ||
            is.na(file.size(temporal)) || file.size(temporal) == 0L) {
          stop("Resposta CKAN buida o descàrrega incompleta.")
        }
        jsonlite::fromJSON(temporal)
      }, error = function(e) e)
      unlink(temporal)

      if (!inherits(resposta, "error")) return(resposta)
      cat("Consulta CKAN, intent", intent, "de 3:",
          conditionMessage(resposta), "\n")
    }
    stop("No s'ha pogut consultar CKAN després de 3 intents. ",
         "Els originals continuen intactes; torna-ho a provar més endavant.")
  }
  resposta <- consultar_ckan(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  idx <- match(noms, recursos$name)
  if (anyNA(idx)) {
    stop("Recursos no localitzats al catàleg: ",
         paste(noms[is.na(idx)], collapse = ", "))
  }
  seleccio <- recursos[idx, , drop = FALSE]
  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(as.character(seleccio$format)) == "CSV"),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )
  registre <- data.frame(
    id_font = rep("F016", length(edicions)),
    edicio = as.character(edicions),
    fitxer = noms,
    url = as.character(seleccio$url),
    ruta_local = rutes,
    md5 = md5_actual,
    stringsAsFactors = FALSE
  )
}

# 3. Validar identificadors i integritat amb el contingut conservat
stopifnot(
  identical(names(registre), columnes),
  nrow(registre) == length(edicions),
  identical(registre$id_font, rep("F016", length(edicions))),
  identical(registre$edicio, as.character(edicions)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(!is.na(registre$url) & grepl("^https://", registre$url)),
  identical(tolower(registre$md5), tolower(md5_actual))
)

# 4. Crear el registre una única vegada
if (!file.exists(sortida)) {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
} else {
  cat("Registre existent: integritat verificada, sense modificacions.\n")
}

# 5. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F016\n")
print(data.frame(
  edicio = edicions,
  fitxer = noms,
  mida_MB = round(mides / 1024^2, 2),
  md5 = md5_actual
), row.names = FALSE)
cat("Edicions registrades:", length(edicions), "de", length(edicions), "\n")
cat("Registre:", sortida, "\n")
cat("2014: referència històrica fora de 2015-2025.\n")
cat("Originals modificats: NO\n")
cat("Validació de procedència completada correctament.\n")

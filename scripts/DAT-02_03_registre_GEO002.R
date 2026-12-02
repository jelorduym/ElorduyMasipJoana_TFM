# ==========================================
# DAT-02.3 - Registre de procedència de GEO002
# Font: Open Data BCN - Unitats administratives de Barcelona
# Període: cartografia de referència (data a verificar)
# ==========================================

# 1. Identificar els quatre originals de GEO002
carpeta <- "dades/originals/GEO002"
sortida <- "metadades/registre_procedencia_GEO002.csv"
id_conjunt <- "20170706-districtes-barris"

capes <- c("Districtes", "Barris", "AEB", "Seccions_censals")
noms <- c(
  "BarcelonaCiutat_Districtes.json",
  "BarcelonaCiutat_Barris.json",
  "BarcelonaCiutat_AreesEstadistiquesBasiques.json",
  "BarcelonaCiutat_SeccionsCensals.json"
)
rutes <- file.path(carpeta, noms)

stopifnot(all(file.exists(rutes)))
mides <- unname(as.numeric(file.info(rutes)$size))
stopifnot(all(!is.na(mides) & mides > 0))
md5 <- unname(as.character(tools::md5sum(rutes)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

# 2. Conservar les dades de procedència ja registrades, si existeixen
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  camps <- c("id_font", "capa", "fitxer", "url", "ruta_local",
             "mida_bytes", "md5")
  stopifnot(all(camps %in% names(registre)))
  idx <- match(noms, registre$fitxer)
  stopifnot(
    nrow(registre) == length(noms),
    !anyNA(idx),
    identical(registre$id_font[idx], rep("GEO002", length(noms))),
    identical(registre$capa[idx], capes),
    identical(registre$ruta_local[idx], rutes),
    identical(registre$mida_bytes[idx], as.character(mides)),
    identical(registre$md5[idx], md5),
    all(grepl("^https://", registre$url[idx]))
  )
  cat("Registre existent: integritat verificada, sense modificacions.\n")

} else {
  # 3. Consultar els identificadors i les URL oficials de CKAN
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Cal el paquet jsonlite per consultar el catàleg CKAN.")
  }
  api <- paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/api/action/package_show?id=", id_conjunt
  )
  resposta <- jsonlite::fromJSON(api)
  stopifnot(isTRUE(resposta$success))
  recursos <- resposta$result$resources
  seleccio <- recursos[match(noms, recursos$name), , drop = FALSE]

  stopifnot(
    identical(as.character(seleccio$name), noms),
    all(toupper(seleccio$format) == "JSON"),
    all(!is.na(seleccio$id) & nzchar(seleccio$id)),
    all(!is.na(seleccio$url) & grepl("^https://", seleccio$url))
  )

  # 4. Crear el registre, sense transformar els originals
  registre <- data.frame(
    id_font = "GEO002",
    id_conjunt = id_conjunt,
    capa = capes,
    fitxer = noms,
    id_recurs_ckan = as.character(seleccio$id),
    url = as.character(seleccio$url),
    ruta_local = rutes,
    mida_bytes = as.character(mides),
    md5 = md5,
    format = "JSON",
    llicencia = "CC BY 4.0",
    data_registre = as.character(Sys.Date()),
    observacions = paste(
      "Cartografia de referència; data de vigència pendent de confirmar.",
      "Conjunt compartit amb cartografia_AEB; recurs individual."
    ),
    stringsAsFactors = FALSE
  )

  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(file.exists(sortida))
  cat("Registre de procedència creat.\n")
}

# 5. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA GEO002\n")
print(data.frame(
  capa = capes,
  fitxer = noms,
  mida_MB = round(mides / 1024^2, 2),
  md5 = md5
), row.names = FALSE)
cat("Originals registrats:", length(md5), "de", length(noms), "\n")
cat("Registre:", sortida, "\n")
cat("Originals modificats: NO\n")
cat("Validació de procedència completada correctament.\n")

# ==========================================
# DAT-02.3 - Registre de procedència de F001-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

library(jsonlite)

# 1. Consultar les metadades oficials
api <- paste0(
  "https://opendata-ajuntament.barcelona.cat/",
  "data/api/3/action/package_show?id=",
  "pad_mdba_sexe_edat-1"
)

resposta <- jsonlite::fromJSON(api)

stopifnot(isTRUE(resposta$success))

recursos <- resposta$result$resources

# 2. Identificar els recursos del període
anys <- 2015:2025

noms <- paste0(
  anys, "_pad_mdba_sexe_edat-1.csv"
)

seleccio <- recursos[
  match(noms, recursos$name),
]

stopifnot(
  nrow(seleccio) == length(anys),
  !anyNA(seleccio$name),
  identical(as.character(seleccio$name), noms),
  all(toupper(seleccio$format) == "CSV"),
  !anyNA(seleccio$id),
  !anyNA(seleccio$url)
)

# 3. Comprovar els fitxers locals
carpeta <- "dades/originals/F001-ALT"

rutes <- file.path(carpeta, noms)

stopifnot(
  all(file.exists(rutes)),
  all(file.info(rutes)$size > 0)
)

# 4. Construir el registre de procedència
registre_f001_alt <- data.frame(
  id_font = "F001-ALT",
  id_dataset = "pad_mdba_sexe_edat-1",
  any = anys,
  data_referencia = paste0(anys, "-01-01"),
  nom_fitxer = noms,
  ruta_local = rutes,
  id_recurs_ckan = seleccio$id,
  url_recurs = seleccio$url,
  mida_bytes = as.numeric(file.info(rutes)$size),
  md5 = unname(tools::md5sum(rutes)),
  data_registre = as.character(Sys.Date()),
  stringsAsFactors = FALSE
)

# 5. Desar el registre sense sobreescriure'l
sortida <- "metadades/registre_procedencia_F001-ALT.csv"

dir.create(
  "metadades",
  recursive = TRUE,
  showWarnings = FALSE
)

if (file.exists(sortida)) {

  anterior <- read.csv(
    sortida,
    stringsAsFactors = FALSE
  )

  if (!identical(
    as.character(anterior$md5),
    as.character(registre_f001_alt$md5)
  )) {
    stop("Els MD5 han canviat. Cal revisar els fitxers.")
  }

  cat("Registre existent: MD5 coincidents.\n")

} else {

  write.csv(
    registre_f001_alt,
    sortida,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )

  cat("Registre de procedència creat.\n")
}

# 6. Resum final
cat("\nRESUM DE PROCEDÈNCIA F001-ALT\n")

cat("Fitxers registrats:",
    nrow(registre_f001_alt), "\n")

cat("Anys:",
    min(anys), "-", max(anys), "\n")

cat("MD5 disponibles:",
    sum(!is.na(registre_f001_alt$md5)), "\n")

cat("Fitxer de metadades:", sortida, "\n")

print(
  registre_f001_alt[
    , c("any", "nom_fitxer", "mida_bytes", "md5")
  ],
  row.names = FALSE
)

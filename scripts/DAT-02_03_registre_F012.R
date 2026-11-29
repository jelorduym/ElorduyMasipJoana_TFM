# ============================================================================
# DAT-02.3 - Registre de procedencia de F012
# Font: Generalitat de Catalunya - Estadistica de les compravendes
# Periode del TFM: 2015-2025
# ============================================================================

# 1. Rutes i fitxers esperats
stopifnot(file.exists("metadades/inventari_fonts.csv"), dir.exists("scripts"))

carpeta <- file.path("dades", "originals", "F012")
sortida <- file.path("metadades", "registre_procedencia_F012.csv")
anys <- 2015:2025
noms <- c(
  "BCN_anual_2015.xls",
  "BCN_anual_2016.xls",
  "BCN_acumulat_2017.xls",
  "BCN_acumulat_2018.xlsx",
  "BCN_acumulat_2019.xlsx",
  "BCN_acumulat_2020.xls",
  "BCN_acumulat_2021.xlsx",
  "BCN_acumulat_2022.xlsx",
  "BCN_acumulat_2023.xlsx",
  "BCN_acumulat_2024.xlsx",
  "Trimestrals_Barcelona_2025.xlsx"
)

stopifnot(length(anys) == 11L, length(noms) == 11L,
          !anyDuplicated(noms))
rutes <- file.path(carpeta, noms)
if (!all(file.exists(rutes))) {
  stop("Falten originals de F012. Executa primer DAT-02.1.")
}

mides <- as.numeric(file.info(rutes)$size)
if (anyNA(mides) || any(mides <= 0)) {
  stop("Hi ha fitxers originals buits o sense mida valida.")
}

md5_actual <- unname(as.character(tools::md5sum(rutes)))
if (anyNA(md5_actual) || !all(grepl("^[a-fA-F0-9]{32}$", md5_actual))) {
  stop("No s'han pogut calcular tots els MD5 de F012.")
}

# 2. URLs i fulls anuals candidats
# Reprodueix les mateixes URLs que DAT-02_01_descarrega_F012.R.
base <- paste0(
  "https://habitatge.gencat.cat/web/.content/home/dades/estadistiques/",
  "01_Estadistiques_de_construccio_i_mercat_immobiliari/",
  "02_Compravenda_i_preu_de_venda/"
)
subdir_general <- "02_Compravendes_d_habitatges_registrades_i_el_preu_de_venda/"
urls <- paste0(base, subdir_general, anys, "/", noms)
urls[anys == 2016] <- paste0(base, "2016/BCN_anual_2016.xls")

fulls_candidats <- c(paste0("4t", substr(2015:2024, 3L, 4L), "_acum"), "2025")

# Comprovacio tecnica dels noms de full; la validacio del periode es fara a DAT-02.2.
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Cal el paquet 'readxl' per verificar els fulls dels originals.")
}
for (i in seq_along(rutes)) {
  fulls <- tryCatch(readxl::excel_sheets(rutes[i]), error = function(e) {
    stop(sprintf("No es poden llegir els fulls de %s: %s",
                 noms[i], conditionMessage(e)))
  })
  if (!(fulls_candidats[i] %in% fulls)) {
    stop(sprintf("No es troba el full anual candidat '%s' a %s.",
                 fulls_candidats[i], noms[i]))
  }
}

# 3. Construir el registre de procedencia
registre <- data.frame(
  id_font = rep("F012", length(anys)),
  any = as.character(anys),
  fitxer = noms,
  ruta_local = rutes,
  url_origen = urls,
  origen_descarrega = rep("Descarrega directa de fitxers Excel oficials", length(anys)),
  format = tolower(tools::file_ext(noms)),
  full_anual_candidat = fulls_candidats,
  cobertura_tfm = rep("2015-2025", length(anys)),
  mida_bytes = as.character(mides),
  md5 = md5_actual,
  stringsAsFactors = FALSE
)
stopifnot(nrow(registre) == 11L,
          !anyDuplicated(registre$any),
          !anyDuplicated(registre$fitxer),
          all(grepl("^https://", registre$url_origen)))

# 4. Crear nomes si no existeix; si existeix, comprovar-lo sense canvis
if (file.exists(sortida)) {
  existent <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  rownames(existent) <- NULL
  if (!identical(existent, registre)) {
    stop(paste(
      "El registre de F012 ja existeix pero no coincideix amb els originals",
      "o amb les metadades esperades. Revisa'l; no se sobreescriu."
    ))
  }
  cat("Registre de procedencia existent: verificat sense modificacions.\n")
} else {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  # Verificar el contingut despres d'escriure'l.
  escrit <- read.csv(sortida, colClasses = "character",
                     fileEncoding = "UTF-8-BOM", check.names = FALSE,
                     stringsAsFactors = FALSE)
  rownames(escrit) <- NULL
  stopifnot(identical(escrit, registre))
  cat("Registre de procedencia creat.\n")
}

# 5. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDENCIA F012\n")
cat("Anualitats:", length(anys), "(2015-2025)\n")
cat("Originals conservats:", sum(grepl("\\.xls$", noms)), "XLS i",
    sum(grepl("\\.xlsx$", noms)), "XLSX\n")
cat("MD5 registrats i verificats:", length(md5_actual), "de", length(anys), "\n")
cat("Fulls anuals candidats: presents als 11 originals; periode pendent de DAT-02.2\n")
cat("Registre:", sortida, "\n")
cat("Validacio de procedencia completada correctament.\n")

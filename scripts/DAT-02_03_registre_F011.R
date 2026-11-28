# ==========================================
# DAT-02.3 - Registre de procedencia F011
# Font: Generalitat de Catalunya / INCASOL
# Mercat de lloguer a Barcelona, districtes i barris
# ==========================================

if (!file.exists("metadades/inventari_fonts.csv")) {
  stop("Executa l'script des de l'arrel del projecte del TFM.")
}

carpeta <- "dades/originals/F011"
ruta_registre <- "metadades/registre_procedencia_F011.csv"
url_origen <- paste0(
  "https://habitatge.gencat.cat/ca/dades/",
  "indicadors_estadistiques/",
  "estadistiques_de_construccio_i_mercat_immobiliari/",
  "mercat_de_lloguer/",
  "lloguers-barcelona-per-districtes-i-barris/"
)

fonts <- data.frame(
  variable = c("contractes", "lloguer_mensual", "lloguer_m2", "superficie"),
  fitxer = c(
    "anual_bcn_contractes.xlsx",
    "anual_bcn_lloguer.xlsx",
    "anual_bcn_lloguer_m2.xlsx",
    "anual_bcn_sup.xlsx"
  ),
  stringsAsFactors = FALSE
)

rutes <- file.path(carpeta, fonts$fitxer)
if (!all(file.exists(rutes))) {
  stop("Falten originals de F011. Executa primer DAT-02.1.")
}

md5 <- unname(tools::md5sum(rutes))
if (anyNA(md5) || any(!nzchar(md5))) {
  stop("No s'han pogut calcular tots els MD5 de F011.")
}

registre <- data.frame(
  id_font = rep("F011", nrow(fonts)),
  variable = fonts$variable,
  fitxer = fonts$fitxer,
  ruta_local = rutes,
  url_origen = rep(url_origen, nrow(fonts)),
  origen_descarrega = rep("Exportacio manual de fitxers XLSX oficials", nrow(fonts)),
  cobertura_tfm = rep("2015-2025", nrow(fonts)),
  mida_bytes = as.numeric(file.info(rutes)$size),
  md5 = md5,
  stringsAsFactors = FALSE
)

stopifnot(nrow(registre) == 4L, !anyDuplicated(registre$fitxer))
dir.create(dirname(ruta_registre), recursive = TRUE, showWarnings = FALSE)

if (file.exists(ruta_registre)) {
  anterior <- read.csv(
    ruta_registre, stringsAsFactors = FALSE,
    fileEncoding = "UTF-8", check.names = FALSE
  )
  rownames(anterior) <- NULL
  if (!identical(anterior, registre)) {
    stop("El registre existent es diferent. Revisa'l; no se sobreescriu.")
  }
  cat("Registre de procedencia existent i verificat.\n")
} else {
  write.csv(
    registre, ruta_registre, row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  cat("Registre de procedencia creat.\n")
}

cat("\nDAT-02.3 - REGISTRE DE PROCEDENCIA F011\n")
cat("Originals conservats: 4 fitxers XLSX\n")
cat("Periode del TFM: 2015-2025\n")
cat("MD5 registrats i verificats: 4 de 4\n")
cat("Registre:", ruta_registre, "\n")
cat("Validacio de procedencia completada correctament.\n")

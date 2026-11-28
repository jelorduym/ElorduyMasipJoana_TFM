# ==========================================
# DAT-02.1 - Descarrega de F011 (2015-2025)
# Font: Generalitat de Catalunya / INCASOL
# Mercat de lloguer a Barcelona, districtes i barris
# ==========================================

if (!file.exists("metadades/inventari_fonts.csv")) {
  stop("Executa l'script des de l'arrel del projecte del TFM.")
}
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Cal el paquet 'readxl' per comprovar els fitxers F011.")
}

carpeta <- "dades/originals/F011"
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

fonts <- data.frame(
  variable = c("contractes", "lloguer_mensual", "lloguer_m2", "superficie"),
  fitxer = c(
    "anual_bcn_contractes.xlsx",
    "anual_bcn_lloguer.xlsx",
    "anual_bcn_lloguer_m2.xlsx",
    "anual_bcn_sup.xlsx"
  ),
  text_titol = c(
    "Nombre de contractes",
    "lloguer mitjà contractual",
    "lloguer contractual per metre quadrat",
    "Superfície mitjana"
  ),
  fila_anys = c(4L, 5L, 5L, 4L),
  fila_barri = c(20L, 21L, 21L, 20L),
  stringsAsFactors = FALSE
)

comprovar_xlsx <- function(ruta, titol_esperat, fila_anys, fila_barri) {
  contingut_zip <- tryCatch(
    utils::unzip(ruta, list = TRUE)$Name,
    error = function(e) character()
  )
  if (!"xl/workbook.xml" %in% contingut_zip) {
    stop("No sembla un XLSX valid: ", basename(ruta))
  }

  subtitol <- readxl::read_excel(
    ruta, sheet = 1, range = "A2", col_names = FALSE
  )
  if (!grepl(titol_esperat, as.character(subtitol[[1]][1]), fixed = TRUE)) {
    stop("El fitxer no correspon a la variable esperada: ", basename(ruta))
  }

  capcalera <- readxl::read_excel(
    ruta, sheet = 1,
    range = sprintf("C%d:M%d", fila_anys, fila_anys),
    col_names = FALSE
  )
  anys <- suppressWarnings(as.integer(as.character(unlist(capcalera, use.names = FALSE))))
  if (!identical(anys, 2025:2015)) {
    stop("Cobertura o ordre dels anys inesperat a: ", basename(ruta))
  }

  barris <- readxl::read_excel(
    ruta, sheet = 1,
    range = sprintf("A%d:B%d", fila_barri, fila_barri + 72L),
    col_names = FALSE
  )
  codis <- suppressWarnings(as.integer(barris[[1]]))
  if (!identical(codis, 1:73) || anyNA(barris[[2]])) {
    stop("No s'han verificat els 73 barris esperats a: ", basename(ruta))
  }

  invisible(TRUE)
}

resultats <- vector("list", nrow(fonts))
for (i in seq_len(nrow(fonts))) {
  desti <- file.path(carpeta, fonts$fitxer[i])
  if (!file.exists(desti)) {
    cat("Selecciona el fitxer de", fonts$variable[i], "\n")
    origen <- file.choose()
    if (!grepl("[.]xlsx$", origen, ignore.case = TRUE)) {
      stop("Selecciona un fitxer XLSX per a ", fonts$variable[i])
    }
    comprovar_xlsx(
      origen, fonts$text_titol[i], fonts$fila_anys[i], fonts$fila_barri[i]
    )
    if (!file.copy(origen, desti, overwrite = FALSE)) {
      stop("No s'ha pogut copiar: ", fonts$fitxer[i])
    }
    md5_origen <- unname(tools::md5sum(origen))
    md5_desti <- unname(tools::md5sum(desti))
    if (!identical(md5_origen, md5_desti)) {
      unlink(desti)
      stop("El MD5 de la copia no coincideix: ", fonts$fitxer[i])
    }
    cat("Original conservat:", desti, "\n")
  } else {
    cat("Original existent; no se sobreescriu:", desti, "\n")
  }

  comprovar_xlsx(
    desti, fonts$text_titol[i], fonts$fila_anys[i], fonts$fila_barri[i]
  )
  resultats[[i]] <- data.frame(
    variable = fonts$variable[i],
    fitxer = fonts$fitxer[i],
    mida_kb = round(file.info(desti)$size / 1024, 1),
    md5 = unname(tools::md5sum(desti)),
    stringsAsFactors = FALSE
  )
}

resum <- do.call(rbind, resultats)
stopifnot(nrow(resum) == 4L, !anyNA(resum$md5))

cat("\nDAT-02.1 - ADQUISICIO F011\n")
print(resum, row.names = FALSE)
cat("Fitxers XLSX verificats: 4 de 4\n")
cat("Cobertura 2015-2025: completa als quatre fitxers\n")
cat("Codis de barri: 1-73 als quatre fitxers\n")
cat("Registre de procedencia: pendent de DAT-02.3\n")
cat("Originals conservats; qualitat dels valors pendent de DAT-02.2.\n")

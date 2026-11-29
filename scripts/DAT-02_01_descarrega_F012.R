# ============================================================================
# DAT-02.1 - Descàrrega de F012
# Font: Generalitat de Catalunya - Estadística de les compravendes
# Període del TFM: 2015-2025
# ============================================================================

# 1. Comprovacions prèvies
stopifnot(
  file.exists("metadades/inventari_fonts.csv"),
  dir.exists("scripts")
)

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Cal instal·lar el paquet 'readxl' per verificar els fulls dels Excel.")
}

carpeta <- file.path("dades", "originals", "F012")
dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)

# 2. URLs dels fitxers anuals oficials
# Cada URL apunta a l'arxiu d'any complet; 2025 conté diversos fulls, inclòs '2025'.
base <- paste0(
  "https://habitatge.gencat.cat/web/.content/home/dades/estadistiques/",
  "01_Estadistiques_de_construccio_i_mercat_immobiliari/",
  "02_Compravenda_i_preu_de_venda/"
)

subdir_general <- "02_Compravendes_d_habitatges_registrades_i_el_preu_de_venda/"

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

urls <- paste0(base, subdir_general, anys, "/", noms)
# El recurs de 2016 es publica en un directori diferent.
urls[anys == 2016] <- paste0(base, "2016/BCN_anual_2016.xls")

stopifnot(length(anys) == 11L, length(noms) == 11L,
          length(unique(noms)) == 11L)

# 3. Descàrrega sense sobreescriptures
# Verifica que la resposta rebuda és realment un fitxer Excel.
es_excel_valid <- function(ruta, extensio) {
  if (!file.exists(ruta) || file.info(ruta)$size < 100L) return(FALSE)
  con <- file(ruta, open = "rb")
  capcalera <- readBin(con, what = "raw", n = 8L)
  close(con)

  if (extensio == "xls") {
    return(identical(as.integer(capcalera),
                     c(208L, 207L, 17L, 224L, 161L, 177L, 26L, 225L)))
  }
  if (extensio == "xlsx") {
    return(length(capcalera) >= 4L &&
             identical(as.integer(capcalera[1:2]), c(80L, 75L)))
  }
  FALSE
}

resultats <- vector("list", length(anys))
for (i in seq_along(anys)) {
  any <- anys[i]
  nom <- noms[i]
  desti <- file.path(carpeta, nom)
  extensio <- tolower(tools::file_ext(nom))
  estat <- "Ja disponible"

  if (!file.exists(desti)) {
    temporal <- tempfile(pattern = "F012_desc_", tmpdir = carpeta,
                         fileext = paste0(".", extensio))

    tryCatch(
      utils::download.file(urls[i], destfile = temporal,
                           mode = "wb", method = "libcurl", quiet = TRUE),
      error = function(e) {
        if (file.exists(temporal)) unlink(temporal)
        stop(sprintf("Error en descarregar %s: %s", any, conditionMessage(e)))
      }
    )

    if (!es_excel_valid(temporal, extensio)) {
      unlink(temporal)
      stop(sprintf("El fitxer descarregat per a %d no és un Excel vàlid.", any))
    }

    # Validar que es pot obrir abans de conservar-lo com a original.
    fulls_temporals <- tryCatch(readxl::excel_sheets(temporal),
                                error = function(e) character())
    if (length(fulls_temporals) == 0L) {
      unlink(temporal)
      stop(sprintf("No es poden llegir els fulls del fitxer %d.", any))
    }
    if (!file.rename(temporal, desti)) {
      unlink(temporal)
      stop(sprintf("No s'ha pogut conservar l'original %s.", nom))
    }
    estat <- "Descarregat"
  }

  if (!es_excel_valid(desti, extensio)) {
    stop(sprintf("Original existent invàlid: %s", desti))
  }
  fulls <- tryCatch(readxl::excel_sheets(desti),
                    error = function(e) stop(
                      sprintf("No es pot llegir %s: %s", nom, conditionMessage(e))
                    ))
  if (length(fulls) == 0L) stop(sprintf("Sense fulls: %s", nom))

  # Identificació orientativa: el full anual es verificarà definitivament
  # en DAT-02.2 llegint també el període consignat dins de cada full.
  any_curt <- substr(as.character(any), 3L, 4L)
  candidats <- fulls[
    tolower(fulls) %in% tolower(c(
      as.character(any),
      paste0("4t", any_curt, "_acum"),
      paste0("4t", any_curt, "acum"),
      paste0("4t", any_curt)
    ))
  ]
  full_candidat <- if (length(candidats)) candidats[1] else "Pendent de revisar"

  resultats[[i]] <- data.frame(
    any = any,
    fitxer = nom,
    estat = estat,
    mida_kb = round(as.numeric(file.info(desti)$size) / 1024, 1),
    md5 = unname(tools::md5sum(desti)),
    nombre_fulls = length(fulls),
    full_anual_candidat = full_candidat,
    stringsAsFactors = FALSE
  )
  cat(sprintf("%d: %s (%s)\n", any, nom, estat))
}

resum <- do.call(rbind, resultats)
rownames(resum) <- NULL

# 4. Resum diagnòstic
cat("\nDAT-02.1 - DESCARREGA F012\n")
print(resum, row.names = FALSE)
cat("Fitxers Excel disponibles:", nrow(resum), "de 11\n")
cat("Cobertura 2015-2025 de fitxers: ", setequal(resum$any, 2015:2025), "\n")
cat("MD5 originals: calculats; registre pendent de DAT-02.3\n")
cat("Fulls anuals i qualitat dels valors: pendents de DAT-02.2\n")
cat("Originals conservats; no s'han modificat ni imputat dades.\n")

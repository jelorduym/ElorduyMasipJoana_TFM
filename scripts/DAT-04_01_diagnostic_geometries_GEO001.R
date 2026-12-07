# ============================================================
# DAT-04.1a - Diagnòstic territorial de les geometries GEO001
# Font: ICGC / Idescat, seccions censals anuals (2015-2025)
# Objectiu: localitzar les geometries invàlides de Catalunya
#            i comprovar si alguna pertany a Barcelona.
# No modifica els originals ni reexecuta DAT-02.
# ============================================================

local({
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Cal el paquet 'sf' a l'entorn del projecte.")
  }

  anys <- 2015:2025
  ruta_registre <- "metadades/registre_procedencia_GEO001.csv"
  sortida_resum <- "metadades/DAT-04_01_resum_GEO001.csv"
  sortida_casos <- "metadades/DAT-04_01_geometries_invalides_GEO001.csv"

  stopifnot(file.exists(ruta_registre))
  registre <- read.csv(
    ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    all(c("id_font", "any", "ruta_local") %in% names(registre)),
    nrow(registre) == length(anys),
    !anyDuplicated(registre$any),
    setequal(registre$any, as.character(anys)),
    all(registre$id_font == "GEO001"),
    all(file.exists(registre$ruta_local))
  )
  registre <- registre[match(as.character(anys), registre$any), , drop = FALSE]

  llegir_any <- function(any, ruta_zip) {
    temporal <- tempfile(pattern = paste0("DAT04_GEO001_", any, "_"))
    dir.create(temporal)
    on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
    utils::unzip(ruta_zip, exdir = temporal)
    shp <- list.files(temporal, pattern = "\\.shp$", full.names = TRUE,
                      recursive = TRUE, ignore.case = TRUE)
    if (length(shp) != 1L) {
      stop("Any ", any, ": s'esperava un únic Shapefile dins del ZIP.")
    }

    d <- sf::st_read(shp, quiet = TRUE, stringsAsFactors = FALSE)
    camps <- c("MUNICIPI", "DISTRICTE", "SECCIO", "MUNDISSEC")
    stopifnot(all(camps %in% names(d)))
    atr <- sf::st_drop_geometry(d)
    atr[camps] <- lapply(atr[camps], as.character)

    es_barcelona <- !is.na(atr$MUNICIPI) &
      startsWith(trimws(atr$MUNICIPI), "08019")
    valid <- sf::st_is_valid(d, NA_on_exception = TRUE)
    invalid <- which(!is.na(valid) & !valid)
    no_verificable <- which(is.na(valid))
    epsg <- sf::st_crs(d)$epsg
    if (is.null(epsg)) epsg <- NA_integer_

    resum <- data.frame(
      any = any,
      seccions_catalunya = nrow(d),
      seccions_barcelona = sum(es_barcelona),
      invalides_catalunya = length(invalid),
      invalides_barcelona = sum(es_barcelona[invalid]),
      invalides_fora_barcelona = sum(!es_barcelona[invalid]),
      no_verificables_catalunya = length(no_verificable),
      no_verificables_barcelona = sum(es_barcelona[no_verificable]),
      claus_duplicades_barcelona = sum(duplicated(atr$MUNDISSEC[es_barcelona])),
      epsg = as.integer(epsg),
      stringsAsFactors = FALSE
    )

    casos <- data.frame(
      any = rep(any, length(invalid)),
      MUNICIPI = trimws(atr$MUNICIPI[invalid]),
      DISTRICTE = trimws(atr$DISTRICTE[invalid]),
      SECCIO = trimws(atr$SECCIO[invalid]),
      MUNDISSEC = trimws(atr$MUNDISSEC[invalid]),
      es_barcelona = es_barcelona[invalid],
      motiu = as.character(sf::st_is_valid(
        d[invalid, , drop = FALSE], reason = TRUE,
        NA_on_exception = TRUE
      )),
      stringsAsFactors = FALSE
    )
    list(resum = resum, casos = casos)
  }

  cat("DAT-04.1a - DIAGNÒSTIC DE GEOMETRIES GEO001\n")
  resultats <- lapply(seq_along(anys), function(i) {
    cat("Analitzant:", anys[i], "\n")
    llegir_any(anys[i], registre$ruta_local[i])
  })
  resum <- do.call(rbind, lapply(resultats, `[[`, "resum"))
  casos <- do.call(rbind, lapply(resultats, `[[`, "casos"))
  rownames(resum) <- NULL
  rownames(casos) <- NULL

  stopifnot(
    identical(resum$any, anys),
    all(resum$seccions_barcelona == 1068L),
    all(resum$claus_duplicades_barcelona == 0L),
    all(resum$epsg == 25831L),
    nrow(casos) == sum(resum$invalides_catalunya),
    sum(casos$es_barcelona) == sum(resum$invalides_barcelona)
  )

  cat("\nRESUM ANUAL\n")
  print(resum, row.names = FALSE)
  cat("\nGEOMETRIES INVÀLIDES\n")
  cat("Catalunya:", sum(resum$invalides_catalunya), "\n")
  cat("Barcelona:", sum(resum$invalides_barcelona), "\n")
  cat("Fora de Barcelona:", sum(resum$invalides_fora_barcelona), "\n")
  cat("No verificables:", sum(resum$no_verificables_catalunya), "\n")
  if (nrow(casos) > 0L) print(casos, row.names = FALSE)

  # Fitxers derivats de diagnòstic: no són dades harmonitzades.
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  escriure <- function(d, ruta) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      anterior <- read.csv(ruta, colClasses = "character",
                           fileEncoding = "UTF-8-BOM", check.names = FALSE)
      actual <- read.csv(tmp, colClasses = "character",
                         fileEncoding = "UTF-8-BOM", check.names = FALSE)
      stopifnot(identical(anterior, actual))
    } else if (!file.copy(tmp, ruta)) {
      stop("No s'ha pogut escriure: ", ruta)
    }
  }
  escriure(resum, sortida_resum)
  escriure(casos, sortida_casos)

  cat("\nDOCUMENTACIÓ\n")
  cat("Resum:", sortida_resum, "\n")
  cat("Incidències:", sortida_casos, "\n")
  cat("Originals i registre de procedència modificats: NO\n")
  cat("Pendent: comparar els límits 2015-2025 i contrastar GEO002.\n")
})

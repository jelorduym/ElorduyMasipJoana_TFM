# ============================================================
# DAT-04.2 - Comparació de geometries de Barcelona: GEO001
# Font: Idescat / ICGC - Seccions censals (2015 i 2025)
# Objectiu: identificar i quantificar canvis geomètrics.
# Sense alterar originals ni harmonitzar geometries.
# ============================================================

local({
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Cal el paquet 'sf' a l'entorn del projecte.")
  }

  anys <- c(2015L, 2025L)
  ruta_registre <- "metadades/registre_procedencia_GEO001.csv"
  ruta_resum <- "metadades/DAT-04_02_resum_GEO001_2015_2025.csv"
  ruta_detall <- "metadades/DAT-04_02_canvis_GEO001_2015_2025.csv"

  stopifnot(file.exists(ruta_registre))
  registre <- read.csv(
    ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  camps <- c("id_font", "any", "ruta_local", "md5")
  stopifnot(all(camps %in% names(registre)))
  idx <- match(as.character(anys), registre$any)
  stopifnot(
    !anyNA(idx), all(registre$id_font[idx] == "GEO001"),
    all(file.exists(registre$ruta_local[idx])),
    identical(
      unname(as.character(tools::md5sum(registre$ruta_local[idx]))),
      registre$md5[idx]
    )
  )

  llegir_barcelona <- function(any, ruta_zip) {
    carpeta <- tempfile(pattern = paste0("DAT04_GEO001_", any, "_"))
    dir.create(carpeta)
    on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
    utils::unzip(ruta_zip, exdir = carpeta)
    shp <- list.files(
      carpeta, pattern = "\\.shp$", full.names = TRUE,
      recursive = TRUE, ignore.case = TRUE
    )
    if (length(shp) != 1L) stop("Any ", any, ": SHP no únic.")

    d <- sf::st_read(shp, quiet = TRUE, stringsAsFactors = FALSE)
    stopifnot(
      all(c("MUNICIPI", "MUNDISSEC") %in% names(d)),
      identical(as.integer(sf::st_crs(d)$epsg), 25831L)
    )
    municipi <- trimws(as.character(d$MUNICIPI))
    d <- d[!is.na(municipi) & startsWith(municipi, "08019"), , drop = FALSE]
    d$MUNDISSEC <- trimws(as.character(d$MUNDISSEC))
    valides <- sf::st_is_valid(d, NA_on_exception = TRUE)
    stopifnot(
      nrow(d) == 1068L, !anyNA(d$MUNDISSEC),
      all(nchar(d$MUNDISSEC) == 11L),
      !anyDuplicated(d$MUNDISSEC),
      all(!sf::st_is_empty(d)), all(!is.na(valides) & valides)
    )
    d[, "MUNDISSEC", drop = FALSE]
  }

  cat("DAT-04.2 - COMPARACIÓ GEO001 2015-2025\n")
  cat("Llegint GEO001 2015 i 2025...\n")
  d15 <- llegir_barcelona(2015L, registre$ruta_local[idx[1]])
  d25 <- llegir_barcelona(2025L, registre$ruta_local[idx[2]])

  # Comparar exactament el conjunt de codis abans de comparar les formes.
  stopifnot(setequal(d15$MUNDISSEC, d25$MUNDISSEC))
  d25 <- d25[match(d15$MUNDISSEC, d25$MUNDISSEC), , drop = FALSE]
  stopifnot(identical(d15$MUNDISSEC, d25$MUNDISSEC))

  # Igualtat topològica: no depèn de l'ordre dels vèrtexs o anells.
  g15 <- sf::st_geometry(d15)
  g25 <- sf::st_geometry(d25)
  igualtats <- sf::st_equals(g15, g25, sparse = TRUE)
  igual <- vapply(seq_along(igualtats), function(i) {
    i %in% igualtats[[i]]
  }, logical(1))

  area15 <- as.numeric(sf::st_area(g15))
  area25 <- as.numeric(sf::st_area(g25))
  stopifnot(all(is.finite(area15) & area15 > 0),
            all(is.finite(area25) & area25 > 0))
  diferencia_pct <- 100 * (area25 - area15) / area15

  # La diferència simètrica identifica límits desplaçats encara que
  # l'àrea total sigui molt similar. Només s'avaluen els codis canviats.
  canvi <- which(!igual)
  dif_sim_m2 <- numeric(nrow(d15))
  if (length(canvi) > 0L) {
    sim <- sf::st_sym_difference(g15[canvi], g25[canvi], by_element = TRUE)
    dif_sim_m2[canvi] <- as.numeric(sf::st_area(sim))
  }
  stopifnot(all(is.finite(dif_sim_m2) & dif_sim_m2 >= 0))
  dif_sim_pct <- 100 * dif_sim_m2 / ((area15 + area25) / 2)

  detall <- data.frame(
    MUNDISSEC = d15$MUNDISSEC[canvi],
    area_2015_m2 = round(area15[canvi], 2),
    area_2025_m2 = round(area25[canvi], 2),
    variacio_area_pct = round(diferencia_pct[canvi], 5),
    diferencia_simetrica_m2 = round(dif_sim_m2[canvi], 2),
    diferencia_simetrica_pct = round(dif_sim_pct[canvi], 5),
    stringsAsFactors = FALSE
  )
  if (nrow(detall) > 0L) {
    detall <- detall[order(-detall$diferencia_simetrica_m2,
                           detall$MUNDISSEC), , drop = FALSE]
    rownames(detall) <- NULL
  }
  resum <- data.frame(
    seccions_2015 = nrow(d15),
    seccions_2025 = nrow(d25),
    codis_coincidents = sum(d15$MUNDISSEC == d25$MUNDISSEC),
    geometries_topologicament_iguals = sum(igual),
    geometries_amb_canvi = length(canvi),
    canvi_area_mes_1_pct = sum(abs(diferencia_pct) > 1),
    max_variacio_area_absoluta_pct = round(max(abs(diferencia_pct)), 5),
    max_diferencia_simetrica_pct = round(max(dif_sim_pct), 5),
    epsg = 25831L
  )

  cat("\nRESUM DE LA COMPARACIÓ\n")
  print(resum, row.names = FALSE)
  cat("\nSECCIONS AMB CANVIS: 10 DIFERÈNCIES MÉS GRANS\n")
  print(utils::head(detall, 10L), row.names = FALSE)

  # Generar només informes derivats; mai modificar els ZIP originals.
  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      antic <- read.csv(ruta, colClasses = "character",
                        fileEncoding = "UTF-8-BOM", check.names = FALSE)
      nou <- read.csv(temporal, colClasses = "character",
                      fileEncoding = "UTF-8-BOM", check.names = FALSE)
      stopifnot(identical(antic, nou))
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure el resultat: ", ruta)
    }
  }
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  escriure_csv(resum, ruta_resum)
  escriure_csv(detall, ruta_detall)

  cat("\nRESULTATS\n")
  cat("Resum:", ruta_resum, "\n")
  cat("Seccions canviades:", ruta_detall, "\n")
  cat("MD5 de GEO001 2015 i 2025: verificats.\n")
  cat("Geometries originals modificades: NO\n")
  cat("Pendent: comparar GEO002 i justificar la vigència temporal.\n")
})

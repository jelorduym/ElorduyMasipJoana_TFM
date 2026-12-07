# ============================================================
# DAT-04.4 - Coherència geomètrica dels 73 barris
# Fonts: GEO001, GEO002 i F001-DEN (claus territorials)
# Període: 2015 i 2025; GEO002 sense any de vigència confirmat
# Objectiu: comparar les geometries agregades per barri.
# Originals i registres de procedència: només lectura.
# ============================================================

local({
  for (p in c("sf", "jsonlite")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Cal el paquet '", p, "' a l'entorn del projecte.")
    }
  }

  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  registres <- list(
    g1 = llegir_csv("metadades/registre_procedencia_GEO001.csv"),
    g2 = llegir_csv("metadades/registre_procedencia_GEO002.csv"),
    den = llegir_csv("metadades/registre_procedencia_denominadors.csv")
  )
  anys <- c("2015", "2025")
  g1 <- registres$g1[match(anys, registres$g1$any), , drop = FALSE]
  g2 <- registres$g2[match("Barris", registres$g2$capa), , drop = FALSE]
  den <- registres$den[registres$den$id_font == "F001-DEN" &
                        registres$den$any %in% anys, , drop = FALSE]
  den <- den[match(anys, den$any), , drop = FALSE]
  stopifnot(nrow(g1) == 2L, nrow(g2) == 1L, nrow(den) == 2L,
            identical(g1$id_font, rep("GEO001", 2L)),
            identical(g2$id_font, "GEO002"),
            identical(den$id_font, rep("F001-DEN", 2L)),
            identical(g1$any, anys), identical(den$any, anys))
  rutes <- c(g1$ruta_local, g2$ruta_local, den$ruta_local)
  md5 <- c(g1$md5, g2$md5, den$md5)
  stopifnot(all(file.exists(rutes)),
            identical(unname(as.character(tools::md5sum(rutes))), md5))

  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  # Les seccions poden estar codificades com a número de secció (SSS)
  # o com a codi compost districte + secció (DDSSS).
  # No es dedueixen codis si el format o el districte són incoherents.
  clau_censal <- function(districte, seccio, any_ref) {
    dd <- codi2(districte)
    x <- trimws(as.character(seccio))
    curt <- !is.na(x) & grepl("^[0-9]{1,3}$", x)
    compost <- !is.na(x) & grepl("^[0-9]{4,5}$", x)
    inesperat <- !(curt | compost)
    if (any(inesperat)) {
      stop("Format de Seccio_Censal no reconegut (", any_ref, "): ",
           paste(utils::head(unique(x[inesperat]), 8L), collapse = ", "))
    }

    ddsss <- character(length(x))
    ddsss[curt] <- paste0(dd[curt], sprintf("%03d", as.integer(x[curt])))
    ddsss[compost] <- sprintf("%05d", as.integer(x[compost]))
    discrepants <- substr(ddsss, 1L, 2L) != dd |
      as.integer(substr(ddsss, 3L, 5L)) < 1L
    if (any(discrepants)) {
      stop("Codi de secció incompatible amb Codi_Districte (", any_ref,
           "). Exemples: ",
           paste(utils::head(unique(paste(dd[discrepants],
                                           x[discrepants], sep = " / ")),
                             8L), collapse = ", "))
    }
    paste0("080193", ddsss)
  }

  # 1. Llegir la capa municipal de barris (WKT en ETRS89 / UTM 31N).
  js <- jsonlite::fromJSON(g2$ruta_local, simplifyVector = FALSE)
  stopifnot(length(js) == 73L, all(vapply(js, is.list, logical(1))))
  camps <- c("codi_districte", "codi_barri", "nom_barri", "geometria_etrs89")
  stopifnot(all(vapply(js, function(x) all(camps %in% names(x)), logical(1))))
  ext <- function(camp) vapply(js, function(x) {
    valor <- x[[camp]]
    stopifnot(is.atomic(valor), length(valor) == 1L, !is.na(valor))
    as.character(valor)
  }, character(1))
  ids_g2 <- codi2(ext("codi_barri"))
  stopifnot(!anyDuplicated(ids_g2), length(unique(ids_g2)) == 73L,
            length(unique(codi2(ext("codi_districte")))) == 10L)
  municipals <- sf::st_as_sfc(ext("geometria_etrs89"), crs = 25831)
  stopifnot(all(!sf::st_is_empty(municipals)),
            all(sf::st_is_valid(municipals, NA_on_exception = TRUE)))
  noms <- setNames(ext("nom_barri"), ids_g2)
  ord <- order(ids_g2)
  municipals <- municipals[ord]
  ids_g2 <- ids_g2[ord]

  # 2. Reconstruir la geometria de cada barri amb les seccions GEO001
  # i la correspondència censal -> barri dels denominadors validats.
  llegir_barris_geo001 <- function(any, ruta_zip, ruta_den) {
    carpeta <- tempfile(pattern = paste0("DAT04_", any, "_"))
    dir.create(carpeta)
    on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
    utils::unzip(ruta_zip, exdir = carpeta)
    shp <- list.files(carpeta, pattern = "\\.shp$", full.names = TRUE,
                      recursive = TRUE, ignore.case = TRUE)
    stopifnot(length(shp) == 1L)
    secs <- sf::st_read(shp, quiet = TRUE, stringsAsFactors = FALSE)
    stopifnot(all(c("MUNICIPI", "MUNDISSEC") %in% names(secs)),
              identical(as.integer(sf::st_crs(secs)$epsg), 25831L))
    secs <- secs[startsWith(trimws(as.character(secs$MUNICIPI)), "08019"), ,
                 drop = FALSE]
    secs$MUNDISSEC <- trimws(as.character(secs$MUNDISSEC))
    stopifnot(nrow(secs) == 1068L, !anyDuplicated(secs$MUNDISSEC),
              all(sf::st_is_valid(secs, NA_on_exception = TRUE)))

    d <- llegir_csv(ruta_den)
    requerits <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
                   "Seccio_Censal", "Valor")
    stopifnot(all(requerits %in% names(d)), nrow(d) == 1068L,
              identical(unique(d$Data_Referencia), paste0(any, "-01-01")))
    clau_den <- clau_censal(d$Codi_Districte, d$Seccio_Censal, any)
    ids_den <- codi2(d$Codi_Barri)
    stopifnot(!anyDuplicated(clau_den))
    if (!setequal(clau_den, secs$MUNDISSEC)) {
      stop("Les claus F001-DEN i GEO001 no coincideixen (", any, "). ",
           "Només en F001-DEN: ",
           paste(utils::head(setdiff(clau_den, secs$MUNDISSEC), 5L),
                 collapse = ", "), "; només en GEO001: ",
           paste(utils::head(setdiff(secs$MUNDISSEC, clau_den), 5L),
                 collapse = ", "))
    }
    stopifnot(setequal(unique(ids_den), ids_g2))
    pos <- match(secs$MUNDISSEC, clau_den)
    stopifnot(!anyNA(pos))
    secs$barri <- ids_den[pos]

    # La unió dissol les divisions internes de les seccions del mateix barri.
    llista <- lapply(ids_g2, function(id) {
      sf::st_union(sf::st_geometry(secs)[secs$barri == id])[[1]]
    })
    geom <- do.call(sf::st_sfc, c(llista, list(crs = 25831)))
    stopifnot(length(geom) == 73L, all(!sf::st_is_empty(geom)),
              all(sf::st_is_valid(geom, NA_on_exception = TRUE)))
    list(geom = geom, assignacions =
           setNames(ids_den[match(sort(clau_den), clau_den)], sort(clau_den)))
  }

  cat("DAT-04.4 - COHERÈNCIA GEOMÈTRICA DELS BARRIS\n")
  cat("Llegint GEO001 2015 i 2025 i agregant les seccions en 73 barris...\n")
  b15 <- llegir_barris_geo001(anys[1], g1$ruta_local[1], den$ruta_local[1])
  b25 <- llegir_barris_geo001(anys[2], g1$ruta_local[2], den$ruta_local[2])
  stopifnot(identical(b15$assignacions, b25$assignacions))
  cat("Correspondències secció-barri estables 2015-2025: 1068 de 1068\n")

  # 3. Comparació per barri amb solapament espacial (IoU) i àrea.
  # Una geometria diferent no equival necessàriament a un límit incompatible.
  comparar <- function(titol, origen, referencia) {
    a <- as.numeric(sf::st_area(origen))
    b <- as.numeric(sf::st_area(referencia))
    stopifnot(length(a) == 73L, length(b) == 73L,
              all(is.finite(a) & a > 0 & is.finite(b) & b > 0))
    inter <- sf::st_intersection(origen, referencia, by_element = TRUE)
    stopifnot(length(inter) == 73L)
    ai <- as.numeric(sf::st_area(inter))
    stopifnot(all(is.finite(ai) & ai >= 0))
    # Estabilització de minúscules diferències de precisió.
    ai <- pmax(0, pmin(ai, pmin(a, b)))
    unio <- a + b - ai
    dif_sim <- pmax(0, a + b - 2 * ai)
    variacio <- 100 * (b - a) / a
    iou <- 100 * ai / unio
    sim <- 100 * dif_sim / ((a + b) / 2)
    detall <- data.frame(
      comparacio = titol, codi_barri = ids_g2,
      nom_barri = unname(noms[ids_g2]),
      area_origen_m2 = round(a, 2), area_referencia_m2 = round(b, 2),
      variacio_area_pct = round(variacio, 5),
      solapament_iou_pct = round(iou, 5),
      diferencia_simetrica_pct = round(sim, 5),
      stringsAsFactors = FALSE
    )
    resum <- data.frame(
      comparacio = titol, barris = length(ids_g2),
      iou_mediana_pct = round(stats::median(iou), 5),
      iou_minim_pct = round(min(iou), 5),
      barris_iou_menys_95_pct = sum(iou < 95),
      barris_variacio_area_mes_1_pct = sum(abs(variacio) > 1),
      max_variacio_area_absoluta_pct = round(max(abs(variacio)), 5),
      max_diferencia_simetrica_pct = round(max(sim), 5),
      stringsAsFactors = FALSE
    )
    list(resum = resum, detall = detall)
  }

  comparacions <- list(
    comparar("GEO001 2015 vs GEO002 (data no confirmada)", b15$geom, municipals),
    comparar("GEO001 2025 vs GEO002 (data no confirmada)", b25$geom, municipals),
    comparar("GEO001 2015 vs GEO001 2025", b15$geom, b25$geom)
  )
  resum <- do.call(rbind, lapply(comparacions, `[[`, "resum"))
  detall <- do.call(rbind, lapply(comparacions, `[[`, "detall"))
  rownames(resum) <- NULL
  rownames(detall) <- NULL
  stopifnot(nrow(resum) == 3L, nrow(detall) == 219L)

  cat("\nRESUM DEL SOLAPAMENT DELS 73 BARRIS\n")
  print(resum, row.names = FALSE)
  cat("\n10 DIFERÈNCIES MÉS GRANS SEGONS SOLAPAMENT (GEO001 2025 - GEO002)\n")
  d <- comparacions[[2]]$detall
  d <- d[order(d$solapament_iou_pct, d$codi_barri), ]
  print(utils::head(d[, c("codi_barri", "nom_barri", "variacio_area_pct",
                          "solapament_iou_pct", "diferencia_simetrica_pct")], 10L),
        row.names = FALSE)

  # 4. Documentar resultats, sense sobreescriure'n versions diferents.
  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      antic <- llegir_csv(ruta)
      nou <- llegir_csv(temporal)
      stopifnot(identical(antic, nou))
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  ruta_resum <- "metadades/DAT-04_04_resum_coherencia_barris.csv"
  ruta_detall <- "metadades/DAT-04_04_detall_coherencia_barris.csv"
  dir.create(dirname(ruta_resum), recursive = TRUE, showWarnings = FALSE)
  escriure_csv(resum, ruta_resum)
  escriure_csv(detall, ruta_detall)

  cat("\nRESULTATS\n")
  cat("Resum:", ruta_resum, "\n")
  cat("Detall:", ruta_detall, "\n")
  cat("MD5 GEO001, GEO002 i F001-DEN: verificats (5 originals).\n")
  cat("Originals i registres de procedència modificats: NO\n")
  cat("GEO002: la vigència temporal continua pendent de confirmar.\n")
})

# ============================================================
# DAT-04.3 - Contrast territorial entre GEO001 i GEO002
# Fonts: GEO001 (2015 i 2025) i GEO002 (cartografia municipal)
# Objectiu: identificar la clau censal i comparar geometries.
# La data efectiva de GEO002 no es pressuposa.
# Originals i registres de procedència: només lectura.
# ============================================================

local({
  for (paquet in c("sf", "jsonlite")) {
    if (!requireNamespace(paquet, quietly = TRUE)) {
      stop("Cal el paquet '", paquet, "' a l'entorn del projecte.")
    }
  }

  ruta_g1 <- "metadades/registre_procedencia_GEO001.csv"
  ruta_g2 <- "metadades/registre_procedencia_GEO002.csv"
  sortida <- "metadades/DAT-04_03_contrast_GEO001_GEO002.csv"
  stopifnot(file.exists(ruta_g1), file.exists(ruta_g2))

  llegir_registre <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  g1 <- llegir_registre(ruta_g1)
  g2 <- llegir_registre(ruta_g2)
  stopifnot(all(c("id_font", "any", "ruta_local", "md5") %in% names(g1)),
            all(c("id_font", "capa", "ruta_local", "md5") %in% names(g2)))

  anys <- c("2015", "2025")
  idx1 <- match(anys, g1$any)
  idx2 <- match("Seccions_censals", g2$capa)
  stopifnot(!anyNA(idx1), !is.na(idx2),
            all(g1$id_font[idx1] == "GEO001"),
            identical(g2$id_font[idx2], "GEO002"))
  rutes <- c(g1$ruta_local[idx1], g2$ruta_local[idx2])
  md5 <- c(g1$md5[idx1], g2$md5[idx2])
  stopifnot(all(file.exists(rutes)),
            identical(unname(as.character(tools::md5sum(rutes))), md5))

  # 1. Llegir la capa municipal tal com està, sense assignar-hi cap any.
  registres <- jsonlite::fromJSON(rutes[3], simplifyVector = FALSE)
  stopifnot(length(registres) == 1068L,
            all(vapply(registres, is.list, logical(1))))
  camps <- unique(unlist(lapply(registres, names), use.names = FALSE))
  stopifnot("geometria_etrs89" %in% camps)

  extreure <- function(camp) {
    vapply(registres, function(x) {
      valor <- x[[camp]]
      if (is.null(valor)) return(NA_character_)
      if (!is.atomic(valor) || length(valor) != 1L) {
        stop("Camp inesperat a GEO002: ", camp)
      }
      as.character(valor)
    }, character(1))
  }
  camps_atributs <- setdiff(camps, c("geometria_etrs89", "geometria_wgs84"))
  atributs <- as.data.frame(setNames(lapply(camps_atributs, extreure),
                                     camps_atributs),
                            stringsAsFactors = FALSE, check.names = FALSE)
  geom <- sf::st_as_sfc(extreure("geometria_etrs89"), crs = 25831)
  stopifnot(length(geom) == 1068L,
            all(!sf::st_is_empty(geom)),
            all(sf::st_is_valid(geom, NA_on_exception = TRUE)))

  cat("DAT-04.3 - CONTRAST GEO001 I GEO002\n")
  cat("\nCAMPS ORIGINALS DE SECCIONS CENSALS (GEO002)\n")
  for (camp in camps_atributs) {
    valors <- unique(atributs[[camp]])
    mostra <- paste(utils::head(valors, 3L), collapse = " | ")
    cat(" - ", camp, ": ", mostra, "\n", sep = "")
  }

  # 2. Reconstruir només una clau inequívoca. Mai unir per ordre de files.
  normalitzar <- function(x) {
    y <- iconv(tolower(x), to = "ASCII//TRANSLIT")
    gsub("[^a-z0-9]", "", y)
  }
  cercar <- function(alternatives) {
    idx <- match(normalitzar(alternatives), normalitzar(names(atributs)))
    idx <- idx[!is.na(idx)]
    if (length(idx)) names(atributs)[idx[1]] else NA_character_
  }
  camp_complet <- cercar(c("MUNDISSEC", "ID_SECCIO_CENSAL_COMPLET",
                            "CODI_SECCIO_COMPLET", "CODI_SC_COMPLET"))
  camp_districte <- cercar(c("CODI_DISTRICTE", "DISTRICTE",
                             "CODI_DIST", "CODI_DISTRICTE_MUNICIPAL"))
  camp_seccio <- cercar(c("CODI_SECCIO_CENSAL", "SECCIO_CENSAL",
                          "CODI_SECCIO", "SECCIO", "CSEC_CENS",
                          "SEC_CENS", "CSecCens", "C_SCIN",
                          "NUM_SECCIO_CENSAL", "CODI_SECCENSAL"))

  if (!is.na(camp_complet)) {
    clau <- trimws(atributs[[camp_complet]])
    clau <- ifelse(grepl("^08019[0-9]{5}$", clau),
                   paste0(substr(clau, 1, 5), "3", substr(clau, 6, 10)),
                   clau)
    criteri <- paste("Codi complet:", camp_complet)
  } else if (!is.na(camp_districte) && !is.na(camp_seccio)) {
    districte <- trimws(atributs[[camp_districte]])
    seccio <- trimws(atributs[[camp_seccio]])
    if (!all(grepl("^[0-9]{1,2}$", districte)) ||
        !all(grepl("^[0-9]{1,3}$", seccio))) {
      stop("Els formats de districte i secció no són inequívocs; ",
           "revisa els camps impresos abans de generar la clau.")
    }
    stopifnot(all(as.integer(districte) %in% 1:10),
              all(as.integer(seccio) %in% 1:999))
    clau <- paste0("080193", sprintf("%02d", as.integer(districte)),
                   sprintf("%03d", as.integer(seccio)))
    criteri <- paste("Districte:", camp_districte,
                    "+ secció:", camp_seccio)
  } else {
    stop("No s'ha identificat una clau censal inequívoca. ",
         "Envia els camps GEO002 impresos per revisar-la; ",
         "no s'ha fet cap unió territorial.")
  }
  stopifnot(length(clau) == 1068L, !anyNA(clau),
            all(grepl("^080193[0-9]{5}$", clau)),
            !anyDuplicated(clau))
  cat("\nClau GEO002 identificada:", criteri, "\n")
  cat("Codis únics GEO002:", length(unique(clau)), "\n")

  # 3. Llegir les dues cartografies anuals de GEO001 i contrastar per codi.
  llegir_g1 <- function(any, ruta_zip) {
    temporal <- tempfile(pattern = paste0("DAT04_", any, "_"))
    dir.create(temporal)
    on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
    utils::unzip(ruta_zip, exdir = temporal)
    shp <- list.files(temporal, pattern = "\\.shp$", full.names = TRUE,
                      recursive = TRUE, ignore.case = TRUE)
    stopifnot(length(shp) == 1L)
    d <- sf::st_read(shp, quiet = TRUE, stringsAsFactors = FALSE)
    stopifnot(all(c("MUNICIPI", "MUNDISSEC") %in% names(d)),
              identical(as.integer(sf::st_crs(d)$epsg), 25831L))
    d <- d[startsWith(trimws(as.character(d$MUNICIPI)), "08019"), , drop = FALSE]
    d$MUNDISSEC <- trimws(as.character(d$MUNDISSEC))
    stopifnot(nrow(d) == 1068L, !anyDuplicated(d$MUNDISSEC),
              all(sf::st_is_valid(d, NA_on_exception = TRUE)))
    d[, "MUNDISSEC", drop = FALSE]
  }

  resum <- do.call(rbind, lapply(seq_along(anys), function(i) {
    anual <- llegir_g1(anys[i], rutes[i])
    stopifnot(setequal(anual$MUNDISSEC, clau))
    pos <- match(anual$MUNDISSEC, clau)
    stopifnot(!anyNA(pos))
    g_anual <- sf::st_geometry(anual)
    g_municipal <- geom[pos]
    relacions <- sf::st_equals(g_anual, g_municipal, sparse = TRUE)
    igual <- vapply(seq_along(relacions), function(j) {
      j %in% relacions[[j]]
    }, logical(1))
    area_anual <- as.numeric(sf::st_area(g_anual))
    area_municipal <- as.numeric(sf::st_area(g_municipal))
    stopifnot(all(is.finite(area_anual) & area_anual > 0),
              all(is.finite(area_municipal) & area_municipal > 0))
    variacio <- abs(100 * (area_municipal - area_anual) / area_anual)
    data.frame(
      any_GEO001 = as.integer(anys[i]),
      referencia_GEO002 = "Vigencia temporal no confirmada",
      codis_coincidents = sum(anual$MUNDISSEC %in% clau),
      geometries_topologicament_iguals = sum(igual),
      geometries_diferents = sum(!igual),
      diferencies_area_mes_1_pct = sum(variacio > 1),
      max_diferencia_area_absoluta_pct = round(max(variacio), 5),
      epsg = 25831L, stringsAsFactors = FALSE
    )
  }))
  rownames(resum) <- NULL
  cat("\nCOMPARACIO GEOMETRICA (SENSE ATRIBUIR ANY A GEO002)\n")
  print(resum, row.names = FALSE)

  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      anterior <- read.csv(ruta, colClasses = "character",
                           fileEncoding = "UTF-8-BOM", check.names = FALSE)
      actual <- read.csv(temporal, colClasses = "character",
                         fileEncoding = "UTF-8-BOM", check.names = FALSE)
      stopifnot(identical(anterior, actual))
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  escriure_csv(resum, sortida)
  cat("\nRESULTATS\n")
  cat("Resum:", sortida, "\n")
  cat("MD5 GEO001 (2015, 2025) i GEO002 (seccions): verificats.\n")
  cat("Originals i registres modificats: NO\n")
  cat("Vigencia de GEO002: NO demostrada per aquesta comparacio.\n")
})

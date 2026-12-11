# ============================================================
# ANA-02.1 - Cartografia descriptiva 2015-2025 (Barcelona)
# D1, D2, D3, D4 i D6: 73 barris; D5: 10 districtes.
# Mapes de canvis i dos contrasts de nivells 2015 / 2025.
# GEO002: geometria comuna per a la visualitzacio; vigencia
# temporal EXACTA no confirmada. No es considera geometria
# autentica d'un any determinat (vegeu DAT-04).
# Sense imputacio, index, classificacio de gentrificacio ni
# modificacio d'originals o resultats analitics previs.
# ============================================================

local({
  for (p in c("sf", "jsonlite")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Cal tenir instal.lat el paquet '", p, "' a l'entorn del TFM.")
    }
  }

  rutes <- c(
    anual = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvi = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv",
    canvi_d5 = "resultats/taules/IND-01_02_variacions_D5_districtes_2015_2025.csv",
    registre_geo = "metadades/registre_procedencia_GEO002.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Falten fitxers: ", paste(rutes[!file.exists(rutes)], collapse = ", "))
  }
  llegir <- function(ruta) {
    read.csv(ruta, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
             check.names = FALSE)
  }
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  clau <- function(any, codi) paste(any, codi, sep = "|")

  b <- llegir(rutes["anual"])
  v <- llegir(rutes["canvi"])
  vd <- llegir(rutes["canvi_d5"])
  b$any <- as.integer(as.character(b$any))
  b$Codi_Barri <- codi2(b$Codi_Barri)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  v$Codi_Districte <- codi2(v$Codi_Districte)
  vd$Codi_Districte <- codi2(vd$Codi_Districte)
  stopifnot(nrow(b) == 803L, nrow(v) == 73L, nrow(vd) == 10L,
            setequal(b$any, 2015:2025),
            !anyDuplicated(clau(b$any, b$Codi_Barri)),
            !anyDuplicated(v$Codi_Barri),
            !anyDuplicated(vd$Codi_Districte),
            all(table(b$any) == 73L),
            setequal(v$Codi_Barri, sprintf("%02d", 1:73)),
            setequal(vd$Codi_Districte, sprintf("%02d", 1:10)))

  # Les capes GEO002 provenen exclusivament dels originals registrats.
  reg <- llegir(rutes["registre_geo"])
  necessaris <- c("capa", "ruta_local", "md5", "id_font")
  stopifnot(all(necessaris %in% names(reg)))
  reg <- reg[match(c("Barris", "Districtes"), reg$capa), , drop = FALSE]
  stopifnot(nrow(reg) == 2L, identical(reg$capa, c("Barris", "Districtes")),
            all(reg$id_font == "GEO002"), all(file.exists(reg$ruta_local)),
            identical(tolower(unname(as.character(tools::md5sum(reg$ruta_local)))),
                      tolower(reg$md5)))

  llegir_capa <- function(ruta, camp, n_esperat) {
    js <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
    requerits <- c(camp, "geometria_etrs89")
    stopifnot(length(js) == n_esperat,
              all(vapply(js, function(z) all(requerits %in% names(z)), logical(1))))
    ext <- function(k) vapply(js, function(z) as.character(z[[k]]), character(1))
    geo <- sf::st_sf(
      codi = codi2(ext(camp)),
      geometry = sf::st_as_sfc(ext("geometria_etrs89"), crs = 25831)
    )
    stopifnot(!anyDuplicated(geo$codi),
              setequal(geo$codi, sprintf("%02d", seq_len(n_esperat))),
              all(!sf::st_is_empty(geo)),
              all(sf::st_is_valid(geo, NA_on_exception = TRUE)),
              identical(as.integer(sf::st_crs(geo)$epsg), 25831L))
    geo[order(geo$codi), , drop = FALSE]
  }
  gb <- llegir_capa(reg$ruta_local[1], "codi_barri", 73L)
  gd <- llegir_capa(reg$ruta_local[2], "Codi_Districte", 10L)

  # Alinear TOTES les dades per clau; mai per posicio original de les files.
  b15 <- b[b$any == 2015L, , drop = FALSE]
  b25 <- b[b$any == 2025L, , drop = FALSE]
  b15 <- b15[match(gb$codi, b15$Codi_Barri), , drop = FALSE]
  b25 <- b25[match(gb$codi, b25$Codi_Barri), , drop = FALSE]
  v <- v[match(gb$codi, v$Codi_Barri), , drop = FALSE]
  vd <- vd[match(gd$codi, vd$Codi_Districte), , drop = FALSE]
  stopifnot(identical(b15$Codi_Barri, gb$codi),
            identical(b25$Codi_Barri, gb$codi),
            identical(v$Codi_Barri, gb$codi),
            identical(vd$Codi_Districte, gd$codi),
            identical(b15$Codi_Districte, b25$Codi_Districte),
            identical(v$Codi_Districte, b15$Codi_Districte))

  # Columnes exactes de IND-01.2 (percentatges, taxes i euros constants).
  conf <- data.frame(
    id = c("D1_25_39", "D2_educacio", "D3_origen", "D4_unipersonals",
           "D6_lloguer_real", "D6_usat_real"),
    titol = c("Poblacio de 25 a 39 anys", "Estudis categoria 5 (16+)",
              "Nascuts fora d'Espanya (25 a 39 anys)",
              "Domicilis unipersonals adults", "Lloguer real per m2",
              "Compravenda real d'habitatge usat per m2"),
    camp_nivell = c(
      "D1_25_39_pct", "D2_cat5_16plus_pct",
      "D3_fora_Espanya_25_39_pct",
      "D4_unipersonals_adults_per_1000_habitants",
      "lloguer_m2_real_2025_F011", "preu_m2_usat_real_2025_F012"),
    camp_canvi = c(
      "D1_25_39_pct_delta_pp", "D2_cat5_16plus_pct_delta_pp",
      "D3_fora_Espanya_25_39_pct_delta_pp",
      "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
      "lloguer_m2_real_2025_F011_variacio_real_pct",
      "preu_m2_usat_real_2025_F012_variacio_real_pct"),
    unitat_nivell = c("% poblacio", "% poblacio de 16+",
                     "% poblacio de 25-39", "domicilis / 1.000 habitants",
                     "euros de 2025 / m2 / mes", "euros de 2025 / m2"),
    unitat_canvi = c("punts percentuals", "punts percentuals",
                    "punts percentuals", "domicilis / 1.000 habitants",
                    "% de variacio real", "% de variacio real"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(conf$camp_nivell %in% names(b)),
            all(conf$camp_canvi %in% names(v)),
            "saldo_interdistrital_per_1000_habitants_delta" %in% names(vd))

  # Controls: els canvis han de provenir dels mateixos barris i dels
  # mateixos valors anuals; no s'han d'obtenir restant medianes anuals.
  quasi_igual <- function(x, y, tolerancia = 1e-5) {
    if (length(x) != length(y) || !identical(is.na(x), is.na(y))) return(FALSE)
    ok <- is.finite(x) & is.finite(y)
    all(abs(x[ok] - y[ok]) <= tolerancia)
  }
  for (i in seq_len(nrow(conf))) {
    p <- conf$camp_nivell[i]
    q <- conf$camp_canvi[i]
    x <- b15[[p]]
    y <- b25[[p]]
    z <- v[[q]]
    stopifnot(is.numeric(x), is.numeric(y), is.numeric(z))
    calculat <- y - x
    if (conf$id[i] %in% c("D6_lloguer_real", "D6_usat_real")) {
      ok <- is.finite(x) & is.finite(y) & x > 0 & y > 0
      calculat <- rep(NA_real_, 73L)
      calculat[ok] <- 100 * (y[ok] / x[ok] - 1)
    }
    stopifnot(all(is.na(x) | is.finite(x)),
              all(is.na(y) | is.finite(y)),
              all(is.na(z) | is.finite(z)))
    if (!quasi_igual(z, calculat)) {
      stop("La variacio no concorda amb els nivells anuals: ", conf$id[i])
    }
  }

  # Escales de color: continua en 7 intervals; cap llindar de
  # gentrificacio. Per als dos mapes temporals, mateixa escala.
  fer_escala <- function(x, conjunta = NULL) {
    z <- if (is.null(conjunta)) x else conjunta
    z <- z[is.finite(z)]
    if (!length(z)) stop("Mapa sense valors observats.")
    if (length(unique(z)) == 1L) {
      centre <- z[1]
      limit_local <- max(abs(centre) * 0.05, 0.1)
      trencs <- seq(centre - limit_local, centre + limit_local, length.out = 8L)
      colors <- grDevices::hcl.colors(7L, "YlOrRd")
    } else if (min(z) < 0 && max(z) > 0) {
      maxim_local <- max(abs(z))
      trencs <- seq(-maxim_local, maxim_local, length.out = 8L)
      colors <- grDevices::colorRampPalette(
        c("#286a9c", "#b3d5e8", "#f5f5f5", "#efae8b", "#a72f32")
      )(7L)
    } else {
      trencs <- seq(min(z), max(z), length.out = 8L)
      colors <- grDevices::hcl.colors(7L, "YlOrRd")
    }
    list(trencs = trencs, colors = colors)
  }
  aplicar_escala <- function(x, escala) {
    col <- rep("#dbdbdb", length(x))
    ok <- is.finite(x)
    col[ok] <- escala$colors[findInterval(x[ok], escala$trencs,
                                         all.inside = TRUE)]
    col
  }

  # Dibuixar una figura amb llegenda EXTERIOR al mapa, per evitar
  # tapar barris petits. Dades absents en gris (mai en zero).
  dibuixar <- function(g, valors, titol, subtitol, unitat, ruta,
                      escala = fer_escala(valors)) {
    if (file.exists(ruta)) {
      cat("Figura ja existent; no es modifica: ", ruta, "\n", sep = "")
      return(invisible(NULL))
    }
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    temp <- tempfile(fileext = ".png")
    on.exit(unlink(temp), add = TRUE)
    grDevices::png(temp, width = 2100L, height = 1300L, res = 175L)
    dev <- grDevices::dev.cur()
    tryCatch({
      graphics::layout(matrix(1:2, nrow = 1L), widths = c(3.2, 1.25))
      graphics::par(mar = c(1.5, 1.5, 5, 1), oma = c(2.2, 0, 0, 0))
      graphics::plot(sf::st_geometry(g), col = aplicar_escala(valors, escala),
                     border = "#ffffff", lwd = 0.35, axes = FALSE,
                     main = titol, cex.main = 1.14, reset = FALSE)
      graphics::mtext(subtitol, side = 3L, line = 0.4, cex = 0.75)
      graphics::par(mar = c(1, 0.5, 2, 1))
      graphics::plot.new()
      graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
      graphics::text(0.06, 0.94, "Llegenda", adj = 0, cex = 1.1, font = 2L)
      graphics::text(0.06, 0.89, unitat, adj = 0, cex = 0.84)
      centres <- seq(0.79, 0.25, length.out = 7L)
      for (j in seq_len(7L)) {
        y <- centres[j]
        graphics::rect(0.06, y - 0.026, 0.21, y + 0.026,
                       col = escala$colors[j], border = NA)
        etiqueta <- sprintf("%.2f a %.2f", escala$trencs[j],
                            escala$trencs[j + 1L])
        graphics::text(0.27, y, etiqueta, adj = 0, cex = 0.74)
      }
      graphics::rect(0.06, 0.16, 0.21, 0.21, col = "#dbdbdb", border = NA)
      graphics::text(0.27, 0.185, "Sense dada", adj = 0, cex = 0.75)
      graphics::text(0.06, 0.09,
                     sprintf("Dades: %d / %d unitats", sum(is.finite(valors)),
                             length(valors)), adj = 0, cex = 0.8)
      graphics::mtext(
        "Geometria comuna GEO002; vigencia temporal no confirmada.",
        side = 1L, line = -1.5, cex = 0.54, outer = TRUE)
    }, finally = grDevices::dev.off(dev))
    if (!file.copy(temp, ruta, overwrite = FALSE)) {
      stop("No s'ha pogut guardar la figura: ", ruta)
    }
    invisible(NULL)
  }

  # Mapes de les sis variacions principals per barri.
  resum <- vector("list", nrow(conf) + 1L)
  for (i in seq_len(nrow(conf))) {
    cfg <- conf[i, , drop = FALSE]
    x <- b15[[cfg$camp_nivell]]
    y <- b25[[cfg$camp_nivell]]
    d <- v[[cfg$camp_canvi]]
    resum[[i]] <- data.frame(
      dimensio = sub("_.*$", "", cfg$id), indicador = cfg$id,
      escala = "barri", n_2015 = sum(is.finite(x)),
      n_2025 = sum(is.finite(y)), n_canvi = sum(is.finite(d)),
      n_sense_canvi = sum(!is.finite(d)),
      mediana_canvi = stats::median(d, na.rm = TRUE),
      unitat_canvi = cfg$unitat_canvi, stringsAsFactors = FALSE
    )
    ruta <- file.path("resultats/figures",
                       paste0("ANA-02_01_canvi_", cfg$id, "_2015_2025.png"))
    dibuixar(gb, d, paste0("Canvi territorial: ", cfg$titol),
             "2015-2025. Canvi del mateix barri; no es classifica gentrificacio.",
             cfg$unitat_canvi, ruta)
  }

  # Mostrar els nivells 2015 i 2025 amb escala de color IDENTICA;
  # la llegenda fa explicita la variacio de cobertura entre anys.
  for (id in c("D2_educacio", "D6_lloguer_real")) {
    i <- match(id, conf$id)
    camp <- conf$camp_nivell[i]
    escala <- fer_escala(b15[[camp]], conjunta = c(b15[[camp]], b25[[camp]]))
    for (any_ref in c(2015L, 2025L)) {
      dades <- if (any_ref == 2015L) b15 else b25
      ruta <- file.path("resultats/figures",
                         paste0("ANA-02_01_nivell_", id, "_", any_ref, ".png"))
      dibuixar(gb, dades[[camp]],
               paste0(conf$titol[i], " - ", any_ref),
               "Escala comuna als dos anys; els barris sense dades apareixen en gris.",
               conf$unitat_nivell[i], ruta, escala = escala)
    }
  }

  # D5, UNICAMENT a escala de districte (10 unitats).
  camp_d5 <- "saldo_interdistrital_per_1000_habitants_delta"
  x_d5 <- vd[[camp_d5]]
  stopifnot(is.numeric(x_d5), all(is.finite(x_d5)))
  resum[[length(resum)]] <- data.frame(
    dimensio = "D5", indicador = "D5_saldo_interdistrital",
    escala = "districte", n_2015 = 10L, n_2025 = 10L,
    n_canvi = 10L, n_sense_canvi = 0L,
    mediana_canvi = stats::median(x_d5),
    unitat_canvi = "delta de taxa / 1.000 habitants", stringsAsFactors = FALSE
  )
  dibuixar(gd, x_d5, "Canvi del saldo residencial interdistrital",
           "2015-2025: diferencia de taxes; NO es el saldo del 2025.",
           "variacio per 1.000 habitants",
           "resultats/figures/ANA-02_01_canvi_D5_districtes_2015_2025.png")

  resum <- do.call(rbind, resum)
  stopifnot(nrow(resum) == 7L, resum$n_canvi[resum$indicador == "D1_25_39"] == 73L,
            resum$n_canvi[resum$indicador == "D2_educacio"] == 68L,
            resum$n_canvi[resum$indicador == "D3_origen"] == 58L,
            resum$n_canvi[resum$indicador == "D6_lloguer_real"] == 73L,
            resum$n_canvi[resum$indicador == "D6_usat_real"] == 68L)

  ruta_resum <- "resultats/taules/ANA-02_01_resum_mapes.csv"
  dir.create(dirname(ruta_resum), recursive = TRUE, showWarnings = FALSE)
  temp <- tempfile(fileext = ".csv")
  on.exit(unlink(temp), add = TRUE)
  write.csv(resum, temp, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta_resum)) {
    stopifnot(identical(readLines(temp, encoding = "UTF-8", warn = FALSE),
                        readLines(ruta_resum, encoding = "UTF-8", warn = FALSE)))
  } else if (!file.copy(temp, ruta_resum, overwrite = FALSE)) {
    stop("No s'ha pogut guardar: ", ruta_resum)
  }

  cat("ANA-02.1 - CARTOGRAFIA DESCRIPTIVA DE BARRIS I DISTRICTES\n")
  print(resum, row.names = FALSE)
  cat("\nFigures: 6 canvis per barri + 4 nivells (D2 i D6) + 1 canvi D5 = 11 PNG\n")
  cat("Resum: ", ruta_resum, "\n", sep = "")
  cat("GEO002, Barris i Districtes: MD5 verificats (2 fitxers).\n")
  cat("Mateixa geometria de visualitzacio, vigencia no confirmada.\n")
  cat("Els grisos son absencies; cap index ni classificacio de gentrificacio.\n")
  cat("Originals i resultats preexistents: sense modificar.\n")
})

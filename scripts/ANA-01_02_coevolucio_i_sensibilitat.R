# ============================================================
# ANA-01.2 - Coevolucio, cobertura i sensibilitat temporal
# TFM Barcelona 2015-2025. Nivell de barri (73 barris).
# Entrades: IND-01.2 (indicadors anuals i variacions 2015-2025).
# Objectiu: verificar associacions descriptives entre canvis,
# comparar mostres i fer sensibilitat de D2 (2015-2023 i panell fix).
# Sense imputacions, inferencia causal, index compost ni exclusions
# permanents de barris. No sobreescriu els resultats precedents.
# ============================================================

local({
  anys <- 2015:2025
  ruta_b <- "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv"
  ruta_v <- "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv"
  stopifnot(file.exists(ruta_b), file.exists(ruta_v))
  llegir <- function(ruta) read.csv(ruta, fileEncoding = "UTF-8-BOM",
                                   check.names = FALSE, stringsAsFactors = FALSE)
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  b <- llegir(ruta_b)
  v <- llegir(ruta_v)
  b$any <- as.integer(b$any)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  stopifnot(nrow(b) == 803L, nrow(v) == 73L,
            setequal(b$any, anys),
            !anyDuplicated(paste(b$any, b$Codi_Barri)),
            !anyDuplicated(v$Codi_Barri),
            setequal(v$Codi_Barri, sprintf("%02d", 1:73)),
            all(table(b$any) == 73L))

  # Codis exactes generats i validats a IND-01.2/ANA-01.1.
  camps_anuals <- c(
    "D2_cat5_16plus_pct",
    "D1_25_39_pct",
    "D1_20_39_pct"
  )
  camps_canvi <- c(
    D1_25_39 = "D1_25_39_pct_delta_pp",
    D1_20_39 = "D1_20_39_pct_delta_pp",
    D2_educacio = "D2_cat5_16plus_pct_delta_pp",
    D3_origen = "D3_fora_Espanya_25_39_pct_delta_pp",
    D4_unipersonals_1000 =
      "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
    D4_pct_domicilis = "D4_unipersonals_adults_pct_domicilis_delta_pp",
    D6_lloguer_real = "lloguer_m2_real_2025_F011_variacio_real_pct",
    D6_usat_real = "preu_m2_usat_real_2025_F012_variacio_real_pct"
  )
  stopifnot(all(camps_anuals %in% names(b)),
            all(camps_canvi %in% names(v)),
            "Nom_Barri" %in% names(b),
            "Codi_Districte" %in% names(v))

  # En tot el diagnòstic, v i els tres anys de b queden alineats per codi.
  any_alineat <- function(any_ref) {
    z <- b[b$any == any_ref, , drop = FALSE]
    pos <- match(v$Codi_Barri, z$Codi_Barri)
    stopifnot(length(pos) == 73L, !anyNA(pos))
    z <- z[pos, , drop = FALSE]
    stopifnot(identical(z$Codi_Barri, v$Codi_Barri))
    z
  }
  b15 <- any_alineat(2015L)
  b23 <- any_alineat(2023L)
  b25 <- any_alineat(2025L)
  stopifnot(identical(b15$Codi_Districte, b25$Codi_Districte),
            identical(b15$Codi_Districte, b23$Codi_Districte))

  # 1. Correlacions de rang dels CANVIS sobre les mateixes unitats.
  # Cada parella pot tenir una mostra distinta. No s'infereix causalitat.
  principals <- c("D1_25_39", "D2_educacio", "D3_origen",
                  "D4_unipersonals_1000", "D6_lloguer_real", "D6_usat_real")
  canvis <- v[unname(camps_canvi[principals])]
  names(canvis) <- principals
  stopifnot(all(vapply(canvis, is.numeric, logical(1))))
  mat <- as.matrix(canvis)
  cc <- stats::complete.cases(mat)
  n_comu <- sum(cc)
  stopifnot(n_comu >= 15L)
  rho <- function(x, y) {
    if (length(x) < 3L || stats::sd(x) == 0 || stats::sd(y) == 0) {
      return(NA_real_)
    }
    unname(stats::cor(x, y, method = "spearman"))
  }
  parelles <- utils::combn(principals, 2L)
  correlacions <- do.call(rbind, lapply(seq_len(ncol(parelles)), function(i) {
    a <- parelles[1L, i]
    z <- parelles[2L, i]
    x <- canvis[[a]]
    y <- canvis[[z]]
    ok <- is.finite(x) & is.finite(y)
    data.frame(indicador_1 = a, indicador_2 = z,
               n_parella = sum(ok), rho_Spearman_parella = rho(x[ok], y[ok]),
               n_mostra_comuna_6 = n_comu,
               rho_Spearman_mostra_comuna_6 = rho(x[cc], y[cc]),
               stringsAsFactors = FALSE)
  }))
  rownames(correlacions) <- NULL
  stopifnot(nrow(correlacions) == 15L,
            all(correlacions$n_parella >= n_comu))

  # 2. Mostra fixa per sexe no es crea aqui: el criteri es de barri.
  # Panell D2: EXACTAMENT els barris amb els onze anys disponibles.
  d2_camp <- "D2_cat5_16plus_pct"
  disponibilitat <- stats::aggregate(
    is.finite(b[[d2_camp]]), by = list(Codi_Barri = b$Codi_Barri),
    FUN = all
  )
  names(disponibilitat)[2L] <- "D2_panell_11_anys"
  barris_panell <- disponibilitat$Codi_Barri[disponibilitat$D2_panell_11_anys]
  stopifnot(length(barris_panell) == 62L)
  resum_panell <- do.call(rbind, lapply(anys, function(a) {
    z <- b[b$any == a, , drop = FALSE]
    z_bal <- z[z$Codi_Barri %in% barris_panell, , drop = FALSE]
    x <- z[[d2_camp]]
    y <- z_bal[[d2_camp]]
    stopifnot(nrow(z_bal) == 62L, all(is.finite(y)))
    data.frame(any = a, n_disponibles = sum(is.finite(x)),
               mediana_mostra_variable = stats::median(x, na.rm = TRUE),
               n_panell_fix = length(y),
               mediana_panell_fix = stats::median(y),
               stringsAsFactors = FALSE)
  }))
  rownames(resum_panell) <- NULL
  stopifnot(nrow(resum_panell) == 11L,
            all(resum_panell$n_panell_fix == 62L))

  # 3. Sensibilitat de D2: 2015-2023 i 2015-2025.
  # Els períodes tenen durada diferent; no es comparen magnituds
  # directament com si tinguessin la mateixa longitud.
  x15 <- b15[[d2_camp]]
  x23 <- b23[[d2_camp]]
  x25 <- b25[[d2_camp]]
  ok15_23 <- is.finite(x15) & is.finite(x23)
  ok15_25 <- is.finite(x15) & is.finite(x25)
  ok_3 <- ok15_23 & is.finite(x25)
  stopifnot(sum(ok15_25) == 68L, sum(ok_3) <= sum(ok15_23),
            sum(ok_3) <= 68L)
  delta_23 <- x23 - x15
  delta_25 <- x25 - x15
  mediana_ok <- function(x, ok) if (sum(ok)) stats::median(x[ok]) else NA_real_
  resum_temporal <- data.frame(
    comparacio = c("2015-2023, totes les parelles",
                   "2015-2025, totes les parelles",
                   "2015-2023, mostra comuna de tres anys",
                   "2015-2025, mostra comuna de tres anys"),
    n = c(sum(ok15_23), sum(ok15_25), sum(ok_3), sum(ok_3)),
    mediana_delta_pp = c(mediana_ok(delta_23, ok15_23),
                         mediana_ok(delta_25, ok15_25),
                         mediana_ok(delta_23, ok_3),
                         mediana_ok(delta_25, ok_3)),
    augmenten = c(sum(delta_23[ok15_23] > 0), sum(delta_25[ok15_25] > 0),
                  sum(delta_23[ok_3] > 0), sum(delta_25[ok_3] > 0)),
    disminueixen = c(sum(delta_23[ok15_23] < 0),
                     sum(delta_25[ok15_25] < 0),
                     sum(delta_23[ok_3] < 0),
                     sum(delta_25[ok_3] < 0)),
    stringsAsFactors = FALSE
  )
  detall_d2 <- data.frame(
    Codi_Barri = v$Codi_Barri, Nom_Barri = b25$Nom_Barri,
    D2_pct_2015 = x15, D2_pct_2023 = x23, D2_pct_2025 = x25,
    canvi_2015_2023_pp = ifelse(ok15_23, delta_23, NA_real_),
    canvi_2015_2025_pp = ifelse(ok15_25, delta_25, NA_real_),
    comparable_3_anys = ok_3,
    D2_panell_11_anys = v$Codi_Barri %in% barris_panell,
    stringsAsFactors = FALSE
  )
  rho_temporal <- rho(delta_23[ok_3], delta_25[ok_3])

  # 4. Sensibilitat de grup d'edat i de seleccio de D4.
  d1_a <- v[[camps_canvi["D1_25_39"]]]
  d1_b <- v[[camps_canvi["D1_20_39"]]]
  d4_taxa <- v[[camps_canvi["D4_unipersonals_1000"]]]
  d4_pct <- v[[camps_canvi["D4_pct_domicilis"]]]
  ok_d4 <- is.finite(d4_pct) & is.finite(d4_taxa)
  stopifnot(all(is.finite(d1_a)), all(is.finite(d1_b)),
            all(is.finite(d4_taxa)), sum(ok_d4) == 32L)
  sensibilitat <- data.frame(
    comprovacio = c("Grups d'edat D1: 25-39 vs 20-39",
                    "D4 per 1000: tots els barris",
                    "D4 per 1000: barris amb % domicilis comparable",
                    "D4 % domicilis: barris amb ambdos anys"),
    n = c(73L, 73L, sum(ok_d4), sum(ok_d4)),
    mediana_canvi = c(stats::median(d1_a), stats::median(d4_taxa),
                      stats::median(d4_taxa[ok_d4]),
                      stats::median(d4_pct[ok_d4])),
    unitat = c("punts percentuals (25-39)",
               "domicilis / 1000 habitants", "domicilis / 1000 habitants",
               "punts percentuals"),
    stringsAsFactors = FALSE
  )
  rho_d1 <- rho(d1_a, d1_b)
  rho_d4 <- rho(d4_taxa[ok_d4], d4_pct[ok_d4])
  disponibilitat_barris <- data.frame(
    Codi_Barri = v$Codi_Barri, Nom_Barri = b25$Nom_Barri,
    D1_25_39 = is.finite(canvis$D1_25_39),
    D2_educacio = is.finite(canvis$D2_educacio),
    D3_origen = is.finite(canvis$D3_origen),
    D4_unipersonals_1000 = is.finite(canvis$D4_unipersonals_1000),
    D4_pct_domicilis = is.finite(d4_pct),
    D6_lloguer_real = is.finite(canvis$D6_lloguer_real),
    D6_usat_real = is.finite(canvis$D6_usat_real),
    mostra_comuna_6 = cc, stringsAsFactors = FALSE
  )

  # 5. Sortides idempotents, protegint continguts existents.
  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      stopifnot(identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                          readLines(ruta, warn = FALSE, encoding = "UTF-8")))
    } else if (!file.copy(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  csv <- list(
    "resultats/taules/ANA-01_02_correlacions_canvis_barris.csv" = correlacions,
    "resultats/taules/ANA-01_02_panell_fix_D2.csv" = resum_panell,
    "resultats/taules/ANA-01_02_sensibilitat_temporal_D2.csv" = resum_temporal,
    "resultats/taules/ANA-01_02_sensibilitat_altres.csv" = sensibilitat,
    "metadades/ANA-01_02_detall_cobertura_barris.csv" = disponibilitat_barris,
    "metadades/ANA-01_02_detall_sensibilitat_D2.csv" = detall_d2
  )
  for (ruta in names(csv)) escriure_csv(csv[[ruta]], ruta)

  # Figures: primera edicio; si ja existeixen, no es sobreescriuen.
  desar_figura <- function(ruta, funcio) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(ruta)) {
      cat("Figura existent, sense modificar: ", ruta, "\n", sep = "")
      return(invisible(NULL))
    }
    temporal <- tempfile(fileext = ".png")
    on.exit(unlink(temporal), add = TRUE)
    grDevices::png(filename = temporal, width = 1700L, height = 1050L,
                   res = 175L)
    tryCatch(funcio(), finally = grDevices::dev.off())
    if (!file.copy(temporal, ruta)) stop("No es pot desar figura: ", ruta)
    invisible(NULL)
  }
  desar_figura("resultats/figures/ANA-01_02_D2_panell_fix_variable.png",
               function() {
    y1 <- resum_panell$mediana_mostra_variable
    y2 <- resum_panell$mediana_panell_fix
    graphics::plot(resum_panell$any, y1, type = "o", pch = 16L,
                   ylim = range(c(y1, y2)), xaxt = "n", xlab = "Any",
                   ylab = "Mediana d'estudis categoria 5 (%)",
                   main = "Evolucio de D2: mostra variable i panell fix")
    graphics::axis(1, at = anys)
    graphics::lines(resum_panell$any, y2, type = "o", pch = 1L, lty = 2L)
    graphics::legend("topleft",
                     legend = c("Barris disponibles de cada any",
                                "Mateixos 62 barris, 2015-2025"),
                     lty = c(1L, 2L), pch = c(16L, 1L), bty = "n")
    graphics::grid()
  })
  desar_figura("resultats/figures/ANA-01_02_D2_vs_lloguer_real.png",
               function() {
    xx <- canvis$D2_educacio
    yy <- canvis$D6_lloguer_real
    ok <- is.finite(xx) & is.finite(yy)
    graphics::plot(xx[ok], yy[ok], pch = 16L,
                   xlab = "Canvi estudis categoria 5, 2015-2025 (p.p.)",
                   ylab = "Variacio real del lloguer per m2, 2015-2025 (%)",
                   main = "Coevolucio descriptiva: educacio i lloguer")
    graphics::abline(h = 0, lty = 3L)
    graphics::abline(v = 0, lty = 3L)
    graphics::mtext(sprintf("n = %d barris; Spearman = %.2f (associacio no causal)",
                             sum(ok), rho(xx[ok], yy[ok])),
                    side = 3L, line = 0.1, cex = 0.8)
    graphics::grid()
  })

  cat("ANA-01.2 - COEVOLUCIO I SENSIBILITAT\n")
  cat("Mostra comuna dels sis indicadors principals: ",
      n_comu, "/73 barris\n", sep = "")
  cat("\nCORRELACIONS DESCRIPTIVES DESTACADES\n")
  mostrar <- correlacions[
    (correlacions$indicador_1 == "D2_educacio" &
       correlacions$indicador_2 %in% c("D3_origen", "D6_lloguer_real",
                                      "D6_usat_real")) |
    (correlacions$indicador_1 == "D6_lloguer_real" &
       correlacions$indicador_2 == "D6_usat_real"),
    c("indicador_1", "indicador_2", "n_parella",
      "rho_Spearman_parella", "rho_Spearman_mostra_comuna_6")
  ]
  print(mostrar, row.names = FALSE, digits = 4)
  cat("\nSENSIBILITAT TEMPORAL D2\n")
  print(resum_temporal, row.names = FALSE, digits = 5)
  cat("Spearman entre canvis D2 2015-2023 i 2015-2025",
      " sobre els mateixos barris: ", round(rho_temporal, 4), "\n", sep = "")
  cat("Panell fix D2 (11 anys): ", length(barris_panell), "/73 barris\n", sep = "")
  cat("\nSENSIBILITAT D1 I D4\n")
  cat("Correlacio entre canvis D1 25-39 i 20-39 (n=73): ",
      round(rho_d1, 4), "\n", sep = "")
  cat("D4: barris amb % de domicilis comparable: ", sum(ok_d4), "/73\n", sep = "")
  cat("Correlacio D4 per 1000 vs % domicilis (n=32): ",
      round(rho_d4, 4), "\n", sep = "")
  cat("\nSORTIDES\n", paste(names(csv), collapse = "\n"),
      "\nresultats/figures/ANA-01_02_D2_panell_fix_variable.png",
      "\nresultats/figures/ANA-01_02_D2_vs_lloguer_real.png\n", sep = "")
  cat("Sense imputacions, index compost o classificacio de gentrificacio.\n",
      "No s'han modificat originals ni resultats precedents.\n", sep = "")
})

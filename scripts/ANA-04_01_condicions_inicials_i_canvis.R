# ============================================================
# ANA-04.1 - Condicions inicials i canvis dels barris, 2015-2025
# TFM Barcelona: 73 barris, D1-D2-D3-D4-D6.
# D5 roman a escala de districte i NO s'atribueix als barris.
# Entrades: indicadors anuals i variacions validats a IND-01.2.
# Objectiu: caracteritzar si el nivell del 2015 s'associa al
# canvi posterior, amb mostres aparellades i sense imputacions.
# No es construeix index compost ni classificacio de gentrificacio.
# Originals i sortides anteriors: nomes lectura.
# ============================================================

local({
  rutes <- c(
    anual = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvi = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Falten entrades: ",
         paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  }

  llegir <- function(ruta) {
    utils::read.csv(ruta, fileEncoding = "UTF-8-BOM",
                    check.names = FALSE, stringsAsFactors = FALSE)
  }
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  mediana <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) return(NA_real_)
    stats::median(x)
  }
  rang <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 3L || stats::sd(x[ok]) == 0 ||
        stats::sd(y[ok]) == 0) return(NA_real_)
    unname(stats::cor(x[ok], y[ok], method = "spearman"))
  }
  equivalent <- function(x, y, tolerancia = 1e-6) {
    length(x) == length(y) &&
      identical(is.na(x), is.na(y)) &&
      all(abs(x[!is.na(x)] - y[!is.na(y)]) < tolerancia)
  }

  b <- llegir(rutes["anual"])
  v <- llegir(rutes["canvi"])
  b$any <- as.integer(as.character(b$any))
  b$Codi_Barri <- codi2(b$Codi_Barri)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  v$Codi_Districte <- codi2(v$Codi_Districte)

  stopifnot(nrow(b) == 803L, nrow(v) == 73L,
            setequal(b$any, 2015:2025),
            !anyDuplicated(paste(b$any, b$Codi_Barri, sep = "|")),
            !anyDuplicated(v$Codi_Barri),
            all(table(b$any) == 73L),
            setequal(v$Codi_Barri, sprintf("%02d", 1:73)),
            all(c("Nom_Barri", "Nom_Districte") %in% names(b)))

  alinear <- function(any_ref) {
    z <- b[b$any == any_ref, , drop = FALSE]
    pos <- match(v$Codi_Barri, z$Codi_Barri)
    stopifnot(!anyNA(pos))
    z <- z[pos, , drop = FALSE]
    stopifnot(identical(z$Codi_Barri, v$Codi_Barri),
              identical(z$Codi_Districte, v$Codi_Districte))
    z
  }
  b15 <- alinear(2015L)
  b25 <- alinear(2025L)
  stopifnot(identical(b15$Nom_Barri, b25$Nom_Barri),
            identical(b15$Codi_Districte, b25$Codi_Districte))

  # Les variables i unitats coincideixen amb IND-01.1 i IND-01.2.
  indicadors <- data.frame(
    dimensio = c("D1", "D1", "D2", "D3", "D4", "D4", "D6", "D6"),
    indicador = c("D1_25_39", "D1_20_39", "D2_educacio",
                  "D3_origen", "D4_unipersonals_per_1000",
                  "D4_unipersonals_pct_domicilis",
                  "D6_lloguer_real", "D6_usat_real"),
    camp_nivell = c(
      "D1_25_39_pct", "D1_20_39_pct",
      "D2_cat5_16plus_pct", "D3_fora_Espanya_25_39_pct",
      "D4_unipersonals_adults_per_1000_habitants",
      "D4_unipersonals_adults_pct_domicilis",
      "lloguer_m2_real_2025_F011", "preu_m2_usat_real_2025_F012"
    ),
    camp_canvi = c(
      "D1_25_39_pct_delta_pp", "D1_20_39_pct_delta_pp",
      "D2_cat5_16plus_pct_delta_pp",
      "D3_fora_Espanya_25_39_pct_delta_pp",
      "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
      "D4_unipersonals_adults_pct_domicilis_delta_pp",
      "lloguer_m2_real_2025_F011_variacio_real_pct",
      "preu_m2_usat_real_2025_F012_variacio_real_pct"
    ),
    unitat_canvi = c(rep("punts percentuals", 4L),
                     "domicilis / 1000 habitants", "punts percentuals",
                     "% real", "% real"),
    tipus = c(rep("diferencia", 6L), "variacio_pct", "variacio_pct"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(indicadors$camp_nivell %in% names(b)),
            all(indicadors$camp_canvi %in% names(v)))

  # Cada resultat usa exactament els barris comparables als dos extrems.
  # "Baix/alt" nomes separa la mostra aparellada pel seu nivell
  # inicial (<= / > mediana); NO es una categoria de gentrificacio.
  resum <- do.call(rbind, lapply(seq_len(nrow(indicadors)), function(i) {
    it <- indicadors[i, ]
    x <- b15[[it$camp_nivell]]
    y <- b25[[it$camp_nivell]]
    canvi <- v[[it$camp_canvi]]
    stopifnot(is.numeric(x), is.numeric(y), is.numeric(canvi))
    esperat <- if (it$tipus == "variacio_pct") {
      z <- rep(NA_real_, 73L)
      ok <- is.finite(x) & is.finite(y) & x > 0 & y > 0
      z[ok] <- 100 * (y[ok] / x[ok] - 1)
      z
    } else y - x
    if (!equivalent(canvi, esperat)) {
      stop("Incoherencia entre valors anuals i canvi: ", it$indicador)
    }
    valid <- is.finite(x) & is.finite(y) & is.finite(canvi)
    x <- x[valid]
    y <- y[valid]
    canvi <- canvi[valid]
    llindar <- mediana(x)
    grup_baix <- x <= llindar
    grup_alt <- x > llindar
    med_baix <- mediana(canvi[grup_baix])
    med_alt <- mediana(canvi[grup_alt])
    data.frame(
      dimensio = it$dimensio, indicador = it$indicador,
      unitat_canvi = it$unitat_canvi,
      n_parelles = length(canvi), n_absents = 73L - length(canvi),
      mediana_nivell_2015_parells = mediana(x),
      mediana_nivell_2025_parells = mediana(y),
      mediana_canvi_parells = mediana(canvi),
      rho_Spearman_inicial_vs_canvi = rang(x, canvi),
      n_grup_inicial_baix = sum(grup_baix),
      n_grup_inicial_alt = sum(grup_alt),
      mediana_canvi_grup_inicial_baix = med_baix,
      mediana_canvi_grup_inicial_alt = med_alt,
      diferenca_medianes_alt_menys_baix = med_alt - med_baix,
      n_augmenten = sum(canvi > 0),
      n_disminueixen = sum(canvi < 0),
      n_variacio_zero = sum(canvi == 0),
      stringsAsFactors = FALSE
    )
  }))
  rownames(resum) <- NULL
  esperats_n <- c(73L, 73L, 68L, 58L, 73L, 32L, 73L, 68L)
  stopifnot(nrow(resum) == 8L,
            identical(as.integer(resum$n_parelles), esperats_n),
            all(resum$n_augmenten + resum$n_disminueixen +
                  resum$n_variacio_zero == resum$n_parelles))

  # Relacions exploratories entre el nivell 2015 d'una dimensio
  # i el canvi 2015-2025 d'una altra. Mostres per parella:
  # aquest exercici no substitueix la mostra comuna ANA-01.2.
  camps <- indicadors[indicadors$indicador %in% c(
    "D1_25_39", "D2_educacio", "D3_origen",
    "D4_unipersonals_per_1000", "D6_lloguer_real", "D6_usat_real"
  ), , drop = FALSE]
  stopifnot(nrow(camps) == 6L)
  relacions <- do.call(rbind, lapply(seq_len(nrow(camps)), function(i) {
    a <- camps[i, ]
    do.call(rbind, lapply(seq_len(nrow(camps)), function(j) {
      f <- camps[j, ]
      x <- b15[[a$camp_nivell]]
      y <- v[[f$camp_canvi]]
      ok <- is.finite(x) & is.finite(y)
      data.frame(
        nivell_inicial = a$indicador, canvi_posterior = f$indicador,
        n_parelles = sum(ok),
        rho_Spearman = rang(x[ok], y[ok]),
        stringsAsFactors = FALSE
      )
    }))
  }))
  rownames(relacions) <- NULL
  stopifnot(nrow(relacions) == 36L,
            all(relacions$n_parelles >= 30L),
            all(relacions$n_parelles <= 73L))

  # Mostra exacta utilitzada per a cada variable, desagregable per barri.
  mostra <- b15[c("Codi_Districte", "Nom_Districte",
                  "Codi_Barri", "Nom_Barri")]
  for (i in seq_len(nrow(indicadors))) {
    it <- indicadors[i, ]
    mostra[[paste0("comparable_", it$indicador)]] <-
      is.finite(b15[[it$camp_nivell]]) &
      is.finite(b25[[it$camp_nivell]]) &
      is.finite(v[[it$camp_canvi]])
  }
  mostra$comparable_6_principals <- with(mostra,
    comparable_D1_25_39 & comparable_D2_educacio & comparable_D3_origen &
    comparable_D4_unipersonals_per_1000 &
    comparable_D6_lloguer_real & comparable_D6_usat_real)
  stopifnot(nrow(mostra) == 73L,
            sum(mostra$comparable_6_principals) == 53L)

  # Figures base R: visuals de relacions, no classificacions territorials.
  figura <- function(ruta, x, y, subtitol, xlab, ylab) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(ruta)) {
      cat("Figura existent, no sobreescrita: ", ruta, "\n", sep = "")
      return(invisible(NULL))
    }
    ok <- is.finite(x) & is.finite(y)
    stopifnot(sum(ok) >= 30L)
    tmp <- tempfile(fileext = ".png")
    on.exit(unlink(tmp), add = TRUE)
    grDevices::png(tmp, width = 1700L, height = 1050L, res = 175L)
    tryCatch({
      graphics::plot(x[ok], y[ok], pch = 16L,
                     xlab = xlab, ylab = ylab, main = subtitol)
      graphics::abline(h = 0, lty = 3L)
      graphics::grid()
      graphics::mtext(sprintf("n = %d barris; Spearman = %.3f (no causal)",
                              sum(ok), rang(x[ok], y[ok])),
                      side = 3L, line = 0.1, cex = 0.8)
    }, finally = grDevices::dev.off())
    if (!file.copy(tmp, ruta)) stop("Error desant figura: ", ruta)
  }
  figura(
    "resultats/figures/ANA-04_01_lloguer_inicial_vs_variacio_real.png",
    b15$lloguer_m2_real_2025_F011,
    v$lloguer_m2_real_2025_F011_variacio_real_pct,
    "Preu inicial i variacio real del lloguer, 2015-2025",
    "Lloguer 2015 (EUR/m2/mes, euros constants de 2025)",
    "Variacio real del lloguer 2015-2025 (%)"
  )
  figura(
    "resultats/figures/ANA-04_01_educacio_inicial_vs_variacio_lloguer.png",
    b15$D2_cat5_16plus_pct,
    v$lloguer_m2_real_2025_F011_variacio_real_pct,
    "Educacio inicial i variacio real del lloguer, 2015-2025",
    "Categoria educativa 5 el 2015 (% poblacio 16+)",
    "Variacio real del lloguer 2015-2025 (%)"
  )

  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    utils::write.csv(z, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(temporal, encoding = "UTF-8", warn = FALSE),
                     readLines(ruta, encoding = "UTF-8", warn = FALSE))) {
        stop("Fitxer existent diferent, no sobreescrit: ", ruta)
      }
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  sortides <- list(
    "resultats/taules/ANA-04_01_nivell_inicial_i_canvi.csv" = resum,
    "resultats/taules/ANA-04_01_correlacions_inicial_vs_canvi.csv" = relacions,
    "metadades/ANA-04_01_disponibilitat_barris.csv" = mostra
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("ANA-04.1 - CONDICIONS INICIALS I CANVIS 2015-2025\n")
  print(resum[c("indicador", "n_parelles",
                "mediana_nivell_2015_parells",
                "mediana_nivell_2025_parells",
                "mediana_canvi_parells",
                "rho_Spearman_inicial_vs_canvi")],
        row.names = FALSE, digits = 5)
  cat("\nCONTRAST DE GRUPS SEGONS NIVELL INICIAL\n")
  print(resum[c("indicador", "n_grup_inicial_baix",
                "n_grup_inicial_alt",
                "mediana_canvi_grup_inicial_baix",
                "mediana_canvi_grup_inicial_alt")],
        row.names = FALSE, digits = 5)
  cat("\nASSOCIACIONS ENTRE DIMENSIONS (EXEMPLES)\n")
  exemples <- relacions[
    (relacions$nivell_inicial == "D2_educacio" &
       relacions$canvi_posterior == "D6_lloguer_real") |
    (relacions$nivell_inicial == "D6_lloguer_real" &
       relacions$canvi_posterior == "D2_educacio") |
    (relacions$nivell_inicial == "D3_origen" &
       relacions$canvi_posterior == "D6_lloguer_real"),
    ]
  print(exemples, row.names = FALSE, digits = 5)
  cat("\nMostra comuna de sis dimensions principals: ",
      sum(mostra$comparable_6_principals), "/73 barris\n", sep = "")
  cat("Sortides:\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("Figures: 2 PNG a resultats/figures/.\n")
  cat("Correlacions descriptives; la correlacio del nivell inicial",
      " amb el propi canvi te acoblament matematic.\n")
  cat("Sense index compost, classificacio de barris ni inferencia causal.\n")
  cat("D5 roman a escala de districte; originals i resultats previs intactes.\n")
})

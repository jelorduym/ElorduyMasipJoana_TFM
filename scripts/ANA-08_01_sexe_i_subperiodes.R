# ============================================================
# ANA-08.1 - Tancament analitic: sexe i subperiodes (2015-2025)
# TFM Barcelona: 73 barris i 10 districtes (D5 separat).
# Reutilitza exclusivament sortides validades d'IND-01.2.
# Sexe F001/F002/F004: 1 = Dona, 2 = Home.
# Sexes: D1/D2/D3, amb parelles de barris comparables.
# Subperiodes: 2015-2019, 2019-2022 i 2022-2025.
# Sense imputacions, inferencia causal, index ni classificacions.
# Fitxers originals i resultats anteriors: nomes lectura.
# ============================================================

local({
  anys <- 2015:2025
  trams <- data.frame(inici = c(2015L, 2019L, 2022L),
                      final = c(2019L, 2022L, 2025L))
  trams$durada_anys <- trams$final - trams$inici
  rutes <- c(
    sexe = "resultats/taules/IND-01_02_indicadors_D1_D2_D3_sexe.csv",
    barris = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    districtes = "resultats/taules/IND-01_02_indicadors_D5_districte.csv"
  )
  if (!all(file.exists(rutes)))
    stop("Entrades absents: ",
         paste(names(rutes)[!file.exists(rutes)], collapse = ", "))

  llegir <- function(ruta) {
    utils::read.csv(ruta, fileEncoding = "UTF-8-BOM",
                    check.names = FALSE, stringsAsFactors = FALSE)
  }
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  s <- llegir(rutes["sexe"])
  b <- llegir(rutes["barris"])
  d5 <- llegir(rutes["districtes"])
  s$any <- as.integer(as.character(s$any))
  b$any <- as.integer(as.character(b$any))
  d5$any <- as.integer(as.character(d5$any))
  s$Codi_Barri <- codi2(s$Codi_Barri)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  d5$Codi_Districte <- codi2(d5$Codi_Districte)
  s$SEXE <- as.character(s$SEXE)
  barris <- sprintf("%02d", 1:73)
  districtes <- sprintf("%02d", 1:10)
  clau <- function(d, cols) do.call(paste, c(d[cols], sep = "|"))
  stopifnot(nrow(s) == 1606L, nrow(b) == 803L, nrow(d5) == 110L,
            setequal(s$any, anys), setequal(b$any, anys),
            setequal(d5$any, anys),
            setequal(s$SEXE, c("1", "2")),
            setequal(b$Codi_Barri, barris),
            setequal(d5$Codi_Districte, districtes),
            !anyDuplicated(clau(s, c("any", "Codi_Barri", "SEXE"))),
            !anyDuplicated(clau(b, c("any", "Codi_Barri"))),
            !anyDuplicated(clau(d5, c("any", "Codi_Districte"))),
            all(table(s$any, s$SEXE) == 73L),
            all(table(b$any) == 73L),
            all(table(d5$any) == 10L))

  # Series per sexe: les tres proporcions tenen el seu denominador
  # propi i es comparen en PUNTS PERCENTUALS, no en % relatiu.
  vars_sexe <- c(
    D1_25_39 = "D1_25_39_pct",
    D2_educacio = "D2_cat5_16plus_pct",
    D3_origen = "D3_fora_Espanya_25_39_pct"
  )
  stopifnot(all(vars_sexe %in% names(s)),
            all(vapply(s[unname(vars_sexe)], is.numeric, logical(1))))

  # Ordenacio territorial estricta, sense correspondencia per posicio
  # entre fitxers i sense assumir que els barris absents tenen valor 0.
  matriu <- function(d, any_ref, camp, sexe = NULL, escala = "barri") {
    z <- d[d$any == any_ref, , drop = FALSE]
    if (!is.null(sexe)) z <- z[z$SEXE == sexe, , drop = FALSE]
    cod <- if (escala == "barri") "Codi_Barri" else "Codi_Districte"
    ordre <- if (escala == "barri") barris else districtes
    pos <- match(ordre, z[[cod]])
    stopifnot(!anyNA(pos), length(pos) == length(ordre),
              all(is.finite(z[[camp]][pos]) | is.na(z[[camp]][pos])))
    z[[camp]][pos]
  }
  estadistics <- function(x) {
    z <- x[is.finite(x)]
    if (!length(z)) return(c(n = 0, mediana = NA_real_,
                             p25 = NA_real_, p75 = NA_real_))
    q <- unname(stats::quantile(z, c(0.25, 0.5, 0.75)))
    c(n = length(z), mediana = q[2], p25 = q[1], p75 = q[3])
  }
  etiqueta <- c("1" = "Dona", "2" = "Home")
  resum_sexe <- do.call(rbind, lapply(names(vars_sexe), function(ind) {
    camp <- vars_sexe[[ind]]
    do.call(rbind, lapply(anys, function(a) {
      do.call(rbind, lapply(c("1", "2"), function(sx) {
        x <- matriu(s, a, camp, sx)
        z <- estadistics(x)
        data.frame(indicador = ind, any = a, SEXE = sx,
                   sexe = unname(etiqueta[sx]), n_disponibles = z["n"],
                   mediana_pct = z["mediana"], p25_pct = z["p25"],
                   p75_pct = z["p75"], stringsAsFactors = FALSE)
      }))
    }))
  }))
  rownames(resum_sexe) <- NULL
  stopifnot(nrow(resum_sexe) == 66L)

  canvis_sexe <- do.call(rbind, lapply(names(vars_sexe), function(ind) {
    camp <- vars_sexe[[ind]]
    do.call(rbind, lapply(c("1", "2"), function(sx) {
      x <- matriu(s, 2015L, camp, sx)
      y <- matriu(s, 2025L, camp, sx)
      variacio <- y - x
      z <- estadistics(variacio)
      data.frame(indicador = ind, SEXE = sx, sexe = unname(etiqueta[sx]),
                 n_parelles = z["n"], mediana_delta_pp = z["mediana"],
                 p25_delta_pp = z["p25"], p75_delta_pp = z["p75"],
                 augmenten = sum(variacio > 0, na.rm = TRUE),
                 disminueixen = sum(variacio < 0, na.rm = TRUE),
                 sense_variacio = sum(variacio == 0, na.rm = TRUE),
                 sense_parella = sum(!is.finite(variacio)),
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(canvis_sexe) <- NULL
  stopifnot(nrow(canvis_sexe) == 6L,
            all(canvis_sexe$n_parelles + canvis_sexe$sense_parella == 73L))

  # Bretxa = proporcio dones - proporcio homes, en EL MATEIX barri.
  # El canvi de bretxa exigeix tenir tots dos sexes el 2015 i el 2025.
  b25 <- b[b$any == 2025L, , drop = FALSE]
  b25 <- b25[match(barris, b25$Codi_Barri), , drop = FALSE]
  stopifnot(identical(b25$Codi_Barri, barris),
            all(c("Nom_Barri", "Codi_Districte") %in% names(b25)))
  bretxa <- function(any_ref, camp) {
    matriu(s, any_ref, camp, "1") - matriu(s, any_ref, camp, "2")
  }
  bretxes_anuals <- do.call(rbind, lapply(names(vars_sexe), function(ind) {
    do.call(rbind, lapply(anys, function(a) {
      x <- bretxa(a, vars_sexe[[ind]])
      z <- estadistics(x)
      data.frame(indicador = ind, any = a,
                 n_barris_dos_sexes = z["n"],
                 mediana_bretxa_dona_menys_home_pp = z["mediana"],
                 p25_bretxa_pp = z["p25"], p75_bretxa_pp = z["p75"],
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(bretxes_anuals) <- NULL
  stopifnot(nrow(bretxes_anuals) == 33L,
            all(bretxes_anuals$n_barris_dos_sexes <= 73L))

  detall_bretxes <- do.call(rbind, lapply(names(vars_sexe), function(ind) {
    camp <- vars_sexe[[ind]]
    x <- bretxa(2015L, camp)
    y <- bretxa(2025L, camp)
    canvi <- y - x
    data.frame(indicador = ind, Codi_Barri = barris,
               Nom_Barri = b25$Nom_Barri,
               Codi_Districte = codi2(b25$Codi_Districte),
               bretxa_2015_pp = x, bretxa_2025_pp = y,
               canvi_bretxa_pp = canvi, stringsAsFactors = FALSE)
  }))
  rownames(detall_bretxes) <- NULL
  resum_bretxes <- do.call(rbind, lapply(names(vars_sexe), function(ind) {
    z <- detall_bretxes[detall_bretxes$indicador == ind, ]
    d <- estadistics(z$canvi_bretxa_pp)
    data.frame(indicador = ind, n_barris_dos_sexes_2015_2025 = d["n"],
               mediana_canvi_bretxa_pp = d["mediana"],
               p25_canvi_bretxa_pp = d["p25"],
               p75_canvi_bretxa_pp = d["p75"],
               bretxa_augmenta = sum(z$canvi_bretxa_pp > 0, na.rm = TRUE),
               bretxa_disminueix = sum(z$canvi_bretxa_pp < 0, na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  rownames(resum_bretxes) <- NULL
  stopifnot(nrow(detall_bretxes) == 219L, nrow(resum_bretxes) == 3L,
            resum_bretxes$n_barris_dos_sexes_2015_2025[1] == 73L,
            resum_bretxes$n_barris_dos_sexes_2015_2025[2] == 68L,
            resum_bretxes$n_barris_dos_sexes_2015_2025[3] == 58L)

  # Subperiodes: els canvis en punts percentuals (D1, D2, D3),
  # en domicilis/1000 habitants (D4) i en % REAL (D6)
  # no es poden sumar entre dimensions ni tractar com unitats iguals.
  vars_trams <- data.frame(
    dimensio = c("D1", "D2", "D3", "D4", "D6", "D6"),
    indicador = c("D1_25_39", "D2_educacio", "D3_origen",
                  "D4_unipersonals", "D6_lloguer_real", "D6_usat_real"),
    camp = c("D1_25_39_pct", "D2_cat5_16plus_pct",
             "D3_fora_Espanya_25_39_pct",
             "D4_unipersonals_adults_per_1000_habitants",
             "lloguer_m2_real_2025_F011",
             "preu_m2_usat_real_2025_F012"),
    tipus = c("pp", "pp", "pp", "per_1000", "preu_real", "preu_real"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(vars_trams$camp %in% names(b)),
            all(vapply(b[vars_trams$camp], is.numeric, logical(1))))
  anys_extrems <- c(2015L, 2019L, 2022L, 2025L)
  calcular <- function(primer, ultim, tipus, durada) {
    ok <- is.finite(primer) & is.finite(ultim)
    if (tipus == "preu_real")
      ok <- ok & primer > 0 & ultim > 0
    canvi <- rep(NA_real_, length(primer))
    per_any <- rep(NA_real_, length(primer))
    if (tipus == "preu_real") {
      canvi[ok] <- 100 * (ultim[ok] / primer[ok] - 1)
      per_any[ok] <- 100 * ((ultim[ok] / primer[ok])^(1 / durada) - 1)
    } else {
      canvi[ok] <- ultim[ok] - primer[ok]
      per_any[ok] <- canvi[ok] / durada
    }
    list(canvi = canvi, anualitzat = per_any)
  }
  detall_trams <- do.call(rbind, lapply(seq_len(nrow(vars_trams)), function(i) {
    info <- vars_trams[i, ]
    vals <- lapply(anys_extrems, function(a) matriu(b, a, info$camp))
    nomes_complets <- Reduce("&", lapply(vals, function(x) {
      if (info$tipus == "preu_real") is.finite(x) & x > 0 else is.finite(x)
    }))
    do.call(rbind, lapply(seq_len(nrow(trams)), function(j) {
      t <- trams[j, ]
      calc <- calcular(vals[[j]], vals[[j + 1L]], info$tipus,
                       t$durada_anys)
      unitat <- switch(info$tipus,
                       pp = "punts percentuals",
                       per_1000 = "domicilis / 1000 habitants",
                       preu_real = "% variacio real")
      data.frame(dimensio = info$dimensio, indicador = info$indicador,
                 unitat_canvi = unitat,
                 inici = t$inici, final = t$final,
                 durada_anys = t$durada_anys, Codi_Barri = barris,
                 canvi = calc$canvi, canvi_anualitzat = calc$anualitzat,
                 disponible_als_quatre_extrems = nomes_complets,
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(detall_trams) <- NULL
  stopifnot(nrow(detall_trams) == 1314L)
  resum_trams <- do.call(rbind, lapply(
    split(detall_trams, interaction(detall_trams$indicador,
                                   detall_trams$inici, drop = TRUE)),
    function(z) {
      ok <- is.finite(z$canvi)
      fix <- ok & z$disponible_als_quatre_extrems
      a <- estadistics(z$canvi)
      af <- estadistics(z$canvi[fix])
      anual <- estadistics(z$canvi_anualitzat)
      anual_fix <- estadistics(z$canvi_anualitzat[fix])
      data.frame(dimensio = z$dimensio[1], indicador = z$indicador[1],
                 inici = z$inici[1], final = z$final[1],
                 durada_anys = z$durada_anys[1],
                 unitat_canvi = z$unitat_canvi[1],
                 n_parelles = sum(ok), n_no_disponibles = sum(!ok),
                 mediana_canvi = a["mediana"],
                 p25_canvi = a["p25"], p75_canvi = a["p75"],
                 mediana_canvi_anualitzat = anual["mediana"],
                 n_panell_quatre_anys = sum(fix),
                 mediana_panell_fix = af["mediana"],
                 mediana_anualitzada_panell_fix = anual_fix["mediana"],
                 augmenten = sum(z$canvi > 0, na.rm = TRUE),
                 disminueixen = sum(z$canvi < 0, na.rm = TRUE),
                 stringsAsFactors = FALSE)
    }
  ))
  resum_trams <- resum_trams[
    order(match(resum_trams$indicador, vars_trams$indicador),
          resum_trams$inici), , drop = FALSE]
  rownames(resum_trams) <- NULL
  stopifnot(nrow(resum_trams) == 18L,
            all(resum_trams$n_parelles + resum_trams$n_no_disponibles == 73L),
            all(resum_trams$n_panell_quatre_anys <= resum_trams$n_parelles),
            all(resum_trams$augmenten + resum_trams$disminueixen <=
                  resum_trams$n_parelles))

  # Verificacio de coherencia dels tres trams: suma de diferencies
  # (pp/per_1000) o producte de factors de variacio (preus reals)
  # equival al canvi 2015-2025 quan hi ha els quatre extrems.
  for (i in seq_len(nrow(vars_trams))) {
    info <- vars_trams[i, ]
    vals <- lapply(anys_extrems, function(a) matriu(b, a, info$camp))
    ok <- Reduce("&", lapply(vals, function(x) {
      if (info$tipus == "preu_real") is.finite(x) & x > 0 else is.finite(x)
    }))
    if (any(ok)) {
      dif <- lapply(seq_len(3L), function(j)
        calcular(vals[[j]], vals[[j + 1L]], info$tipus,
                 trams$durada_anys[j])$canvi)
      global <- calcular(vals[[1L]], vals[[4L]], info$tipus, 10L)$canvi
      conjunt <- if (info$tipus == "preu_real")
        100 * (Reduce("*", lapply(dif, function(x) 1 + x / 100)) - 1)
        else Reduce("+", dif)
      stopifnot(all(abs(global[ok] - conjunt[ok]) < 1e-7))
    }
  }

  # D5 es calcula nomes per districte, sense distribuir fluxos als barris.
  camp_d5 <- "saldo_interdistrital_per_1000_habitants"
  stopifnot(camp_d5 %in% names(d5))
  detall_d5 <- do.call(rbind, lapply(seq_len(nrow(trams)), function(j) {
    t <- trams[j, ]
    primer <- matriu(d5, t$inici, camp_d5, escala = "districte")
    ultim <- matriu(d5, t$final, camp_d5, escala = "districte")
    calc <- calcular(primer, ultim, "per_1000", t$durada_anys)
    data.frame(inici = t$inici, final = t$final,
               durada_anys = t$durada_anys, Codi_Districte = districtes,
               saldo_per_1000_inici = primer, saldo_per_1000_final = ultim,
               delta_saldo_per_1000 = calc$canvi,
               delta_anualitzat_per_1000 = calc$anualitzat,
               stringsAsFactors = FALSE)
  }))
  rownames(detall_d5) <- NULL
  stopifnot(nrow(detall_d5) == 30L, all(is.finite(detall_d5$delta_saldo_per_1000)))
  resum_d5 <- do.call(rbind, lapply(split(detall_d5, detall_d5$inici),
                                    function(z) {
    data.frame(inici = z$inici[1], final = z$final[1],
               n_districtes = nrow(z),
               mediana_delta_saldo_per_1000 = stats::median(z$delta_saldo_per_1000),
               mediana_delta_anualitzat_per_1000 =
                 stats::median(z$delta_anualitzat_per_1000))
  }))
  rownames(resum_d5) <- NULL

  # Sense sobreescriure resultats antics o una versio diferent.
  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                     readLines(ruta, warn = FALSE, encoding = "UTF-8")))
        stop("Fitxer existent diferent (NO modificat): ", ruta)
    } else if (!file.copy(tmp, ruta)) stop("Error escrivint: ", ruta)
  }
  fitxers <- list(
    "resultats/taules/ANA-08_01_sexe_resum_anual.csv" = resum_sexe,
    "resultats/taules/ANA-08_01_sexe_canvis_2015_2025.csv" = canvis_sexe,
    "resultats/taules/ANA-08_01_bretxa_sexe_resum_anual.csv" = bretxes_anuals,
    "resultats/taules/ANA-08_01_bretxa_sexe_canvi_resum.csv" = resum_bretxes,
    "resultats/taules/ANA-08_01_bretxa_sexe_detall_barris.csv" = detall_bretxes,
    "resultats/taules/ANA-08_01_subperiodes_resum_barris.csv" = resum_trams,
    "resultats/taules/ANA-08_01_subperiodes_detall_barris.csv" = detall_trams,
    "resultats/taules/ANA-08_01_subperiodes_resum_D5.csv" = resum_d5,
    "resultats/taules/ANA-08_01_subperiodes_detall_D5.csv" = detall_d5
  )
  for (ruta in names(fitxers)) escriure_csv(fitxers[[ruta]], ruta)

  # Una figura realment util: bretxa de sexe entre els MATEIXOS barris
  # en cada any (la mostra anual pot variar).
  fig <- "resultats/figures/ANA-08_01_bretxes_sexe_D1_D2_D3.png"
  if (!file.exists(fig)) {
    dir.create(dirname(fig), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".png")
    grDevices::png(tmp, width = 1680L, height = 1000L, res = 170L)
    tryCatch({
      primer <- bretxes_anuals[
        bretxes_anuals$indicador == names(vars_sexe)[1L], ]
      yy <- bretxes_anuals$mediana_bretxa_dona_menys_home_pp
      graphics::plot(primer$any,
                     primer$mediana_bretxa_dona_menys_home_pp,
                     type = "o", pch = 16L, xaxt = "n",
                     ylim = range(yy, finite = TRUE),
                     xlab = "Any",
                     ylab = "Mediana de la bretxa dones - homes (p.p.)",
                     main = "Bretxa de sexe als barris amb dades dels dos sexes")
      graphics::axis(1L, at = anys)
      graphics::abline(h = 0, lty = 3L)
      colors <- c("black", "gray40", "gray70")
      for (i in seq_along(vars_sexe)) {
        x <- bretxes_anuals[
          bretxes_anuals$indicador == names(vars_sexe)[i], ]
        graphics::lines(x$any, x$mediana_bretxa_dona_menys_home_pp,
                        type = "o", pch = c(16L, 1L, 15L)[i],
                        lty = i, col = colors[i])
      }
      graphics::legend("topleft", legend = names(vars_sexe),
                       lty = seq_along(vars_sexe), col = colors,
                       pch = c(16L, 1L, 15L), bty = "n")
      graphics::grid()
    }, finally = grDevices::dev.off())
    if (!file.copy(tmp, fig)) stop("Error desant figura: ", fig)
    unlink(tmp)
  }

  cat("ANA-08.1 - TANCAMENT: SEXE I SUBPERIODES\n")
  cat("\nCANVIS 2015-2025 PER SEXE (MEDIANA PP)\n")
  print(canvis_sexe[c("indicador", "sexe", "n_parelles",
                      "mediana_delta_pp", "augmenten", "disminueixen")],
        row.names = FALSE, digits = 5)
  cat("\nCANVI DE BRETXA DONA MENYS HOME, MATEIXOS BARRIS\n")
  print(resum_bretxes, row.names = FALSE, digits = 5)
  cat("\nSUBPERIODES PER BARRI (MOSTRA DE PARELLES DISPONIBLES)\n")
  print(resum_trams[c("indicador", "inici", "final", "n_parelles",
                      "mediana_canvi", "mediana_canvi_anualitzat",
                      "n_panell_quatre_anys")],
        row.names = FALSE, digits = 5)
  cat("\nSUBPERIODES D5 PER DISTRICTE\n")
  print(resum_d5, row.names = FALSE, digits = 5)
  cat("\nSORTIDES: ", length(fitxers), " CSV i 1 PNG.\n", sep = "")
  cat(paste(names(fitxers), collapse = "\n"), "\n", fig, "\n", sep = "")
  cat("Per als preus: variacions reals i taxa composta anual (CAGR).\n")
  cat("Per als percentatges: diferencies en p.p. i p.p./any.\n")
  cat("D5: delta de taxa per 1000 habitants, separat per districte.\n")
  cat("Medians no ponderades; manca de dades mai igualada a zero.\n")
  cat("Sense inferencia causal, index ni modificacions d'originals.\n")
})

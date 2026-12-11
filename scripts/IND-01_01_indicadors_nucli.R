# ============================================================
# IND-01.1 - Indicadors del nucli principal D1, D2, D4 i D6
# Barcelona: 73 barris, 2015-2025; detall D1 i D2 per sexe
# Entrades: components integrats i validats INT-01.2 i INT-01.3
# D1 / D2: percentatges; D4: taxes per 1.000 habitants i
#          percentatge de domicilis (nomes total estricte);
# D6: preus nominals per m2, sense ajust per IPC.
# Canvi 2015-2025: p.p., per mil o % segons l'indicador.
# Sense imputacions. Originals i registres: nomes lectura.
# ============================================================

local({
  fitxers <- c(
    barri = "dades/intermedies/INT-01_03_components_D1_D2_D4_D6_barri.rds",
    sexe = "dades/intermedies/INT-01_02_components_D1_D2_sexe.rds"
  )
  if (!all(file.exists(fitxers))) {
    stop("Entrades absents: ",
         paste(names(fitxers)[!file.exists(fitxers)], collapse = ", "))
  }
  b <- readRDS(fitxers["barri"])
  s <- readRDS(fitxers["sexe"])

  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  preparar <- function(d, detall_sexe = FALSE) {
    camps <- c("any", "Codi_Districte", "Codi_Barri",
               if (detall_sexe) "SEXE")
    stopifnot(all(camps %in% names(d)))
    d$any <- as.integer(as.character(d$any))
    d$Codi_Districte <- codi2(d$Codi_Districte)
    d$Codi_Barri <- codi2(d$Codi_Barri)
    if (detall_sexe) d$SEXE <- as.character(d$SEXE)
    stopifnot(!anyNA(d[camps]), all(d$any %in% 2015:2025))
    d
  }
  clau <- function(d, detall_sexe = FALSE) {
    camps <- c("any", "Codi_Barri", if (detall_sexe) "SEXE")
    do.call(paste, c(d[camps], sep = "|"))
  }
  b <- preparar(b)
  s <- preparar(s, TRUE)
  stopifnot(
    nrow(b) == 803L, nrow(s) == 1606L,
    !anyDuplicated(clau(b)), !anyDuplicated(clau(s, TRUE)),
    all(table(b$any) == 73L), all(table(s$any) == 146L),
    setequal(b$Codi_Barri, sprintf("%02d", 1:73)),
    setequal(s$SEXE, c("1", "2")),
    all(table(clau(s)) == 2L)
  )

  camps_dem <- c("poblacio_total", "poblacio_25_39",
                 "poblacio_20_39", "numerador_edu_cat5",
                 "denominador_edu_16plus", "disponible_D2")
  camps_d4 <- c("domicilis_unipersonals_18plus_F005",
                "domicilis_unipersonals_totes_edats_F005_ALT",
                "domicilis_total_candidat_estricte",
                "disponible_total_domicilis", "origen_total_domicilis")
  camps_d6 <- c("lloguer_m2_nominal_F011", "estat_lloguer_m2_F011",
                "preu_m2_usat_nominal_F012", "estat_preu_m2_usat_F012")
  stopifnot(all(c(camps_dem, camps_d4, camps_d6) %in% names(b)),
            all(c(camps_dem, "SEXE", "origen_denominador_D2") %in% names(s)))

  taxa <- function(num, den, escala = 100) {
    # NA si falta el numerador o el denominador, o si den <= 0.
    valid <- is.finite(num) & is.finite(den) & den > 0
    z <- rep(NA_real_, length(num))
    z[valid] <- escala * num[valid] / den[valid]
    z
  }

  # D1 i D2: coherencia numerador / denominador i per sexe.
  for (d in list(b, s)) {
    stopifnot(
      all(is.finite(d$poblacio_total) & d$poblacio_total > 0),
      all(is.finite(d$poblacio_25_39) & d$poblacio_25_39 >= 0),
      all(is.finite(d$poblacio_20_39) & d$poblacio_20_39 >= 0),
      all(d$poblacio_25_39 <= d$poblacio_20_39),
      all(d$poblacio_20_39 <= d$poblacio_total),
      all(is.finite(d$numerador_edu_cat5) & d$numerador_edu_cat5 >= 0),
      all(!is.na(d$disponible_D2)),
      all(is.na(d$denominador_edu_16plus) == !d$disponible_D2),
      all(d$denominador_edu_16plus[d$disponible_D2] > 0),
      all(d$numerador_edu_cat5[d$disponible_D2] <=
            d$denominador_edu_16plus[d$disponible_D2])
    )
  }
  stopifnot(sum(s$disponible_D2) == 1553L)
  totals <- aggregate(
    s[c("poblacio_total", "poblacio_25_39",
        "poblacio_20_39", "numerador_edu_cat5")],
    by = s[c("any", "Codi_Barri")], FUN = sum
  )
  pos <- match(clau(b), clau(totals))
  stopifnot(!anyNA(pos))
  for (camp in c("poblacio_total", "poblacio_25_39",
                 "poblacio_20_39", "numerador_edu_cat5")) {
    stopifnot(all(b[[camp]] == totals[[camp]][pos]))
  }

  # D4: els percentatges sobre domicilis nomes es calculen amb el
  # total estrictament complet; l'indicador per 1.000 habitants es
  # diferencia explicitament de la proporcio de domicilis.
  stopifnot(
    all(is.finite(b$domicilis_unipersonals_18plus_F005) &
          b$domicilis_unipersonals_18plus_F005 >= 0),
    all(is.finite(b$domicilis_unipersonals_totes_edats_F005_ALT) &
          b$domicilis_unipersonals_totes_edats_F005_ALT >= 0),
    all(b$domicilis_unipersonals_18plus_F005 <=
          b$domicilis_unipersonals_totes_edats_F005_ALT),
    all(!is.na(b$disponible_total_domicilis)),
    all(is.na(b$domicilis_total_candidat_estricte) ==
          !b$disponible_total_domicilis),
    all(b$domicilis_total_candidat_estricte[
      b$disponible_total_domicilis] > 0),
    all(b$domicilis_unipersonals_totes_edats_F005_ALT[
      b$disponible_total_domicilis] <=
      b$domicilis_total_candidat_estricte[
        b$disponible_total_domicilis]),
    sum(b$disponible_total_domicilis) == 466L
  )

  # D6: valors no disponibles i zeros de preu no es converteixen en 0.
  stopifnot(
    all(b$estat_lloguer_m2_F011 %in% c("disponible", "no_disponible")),
    all(b$estat_preu_m2_usat_F012 %in%
          c("disponible", "zero_preu_no_interpretable", "no_disponible")),
    all(is.na(b$lloguer_m2_nominal_F011) ==
          (b$estat_lloguer_m2_F011 != "disponible")),
    all(is.na(b$preu_m2_usat_nominal_F012) ==
          (b$estat_preu_m2_usat_F012 != "disponible")),
    all(b$lloguer_m2_nominal_F011[
      b$estat_lloguer_m2_F011 == "disponible"] > 0),
    all(b$preu_m2_usat_nominal_F012[
      b$estat_preu_m2_usat_F012 == "disponible"] > 0),
    sum(b$estat_lloguer_m2_F011 == "disponible") == 793L,
    sum(b$estat_preu_m2_usat_F012 == "disponible") == 783L
  )

  # Indicadors per barri: conservar 803 files, amb NA explicits.
  b$D1_25_39_pct <- taxa(b$poblacio_25_39, b$poblacio_total)
  b$D1_20_39_pct <- taxa(b$poblacio_20_39, b$poblacio_total)
  b$D2_cat5_16plus_pct <- taxa(b$numerador_edu_cat5,
                                b$denominador_edu_16plus)
  b$D4_unipersonals_adults_per_1000_habitants <-
    taxa(b$domicilis_unipersonals_18plus_F005,
         b$poblacio_total, escala = 1000)
  b$D4_unipersonals_adults_pct_domicilis <-
    taxa(b$domicilis_unipersonals_18plus_F005,
         b$domicilis_total_candidat_estricte)
  b$D4_unipersonals_totes_edats_pct_domicilis <-
    taxa(b$domicilis_unipersonals_totes_edats_F005_ALT,
         b$domicilis_total_candidat_estricte)

  stopifnot(
    all(b$D1_25_39_pct >= 0 & b$D1_25_39_pct <= 100),
    all(b$D1_20_39_pct >= 0 & b$D1_20_39_pct <= 100),
    all(b$D2_cat5_16plus_pct[!is.na(b$D2_cat5_16plus_pct)] >= 0),
    all(b$D2_cat5_16plus_pct[!is.na(b$D2_cat5_16plus_pct)] <= 100),
    all(b$D4_unipersonals_adults_per_1000_habitants >= 0 &
          b$D4_unipersonals_adults_per_1000_habitants <= 1000),
    all(b$D4_unipersonals_adults_pct_domicilis[
      !is.na(b$D4_unipersonals_adults_pct_domicilis)] <= 100),
    all(b$D4_unipersonals_totes_edats_pct_domicilis[
      !is.na(b$D4_unipersonals_totes_edats_pct_domicilis)] <= 100),
    sum(!is.na(b$D2_cat5_16plus_pct)) ==
      sum(b$disponible_D2),
    sum(!is.na(b$D4_unipersonals_adults_pct_domicilis)) == 466L
  )

  # Detall per sexe de D1 i D2, sense sumar percentatges entre sexes.
  s$D1_25_39_pct <- taxa(s$poblacio_25_39, s$poblacio_total)
  s$D1_20_39_pct <- taxa(s$poblacio_20_39, s$poblacio_total)
  s$D2_cat5_16plus_pct <- taxa(s$numerador_edu_cat5,
                                s$denominador_edu_16plus)
  stopifnot(sum(!is.na(s$D2_cat5_16plus_pct)) == 1553L)

  # Variacions 2015 -> 2025. En comparacions incompletes, NA.
  x15 <- b[b$any == 2015L, , drop = FALSE]
  x25 <- b[b$any == 2025L, , drop = FALSE]
  x15 <- x15[order(x15$Codi_Barri), , drop = FALSE]
  x25 <- x25[match(x15$Codi_Barri, x25$Codi_Barri), , drop = FALSE]
  stopifnot(nrow(x15) == 73L, nrow(x25) == 73L,
            identical(x15$Codi_Barri, x25$Codi_Barri),
            identical(x15$Codi_Districte, x25$Codi_Districte))
  canvis <- x15[c("Codi_Districte", "Codi_Barri")]

  variacio_pp <- c("D1_25_39_pct", "D1_20_39_pct",
                   "D2_cat5_16plus_pct",
                   "D4_unipersonals_adults_pct_domicilis",
                   "D4_unipersonals_totes_edats_pct_domicilis")
  variacio_per_mil <- "D4_unipersonals_adults_per_1000_habitants"
  variacio_preus <- c("lloguer_m2_nominal_F011",
                      "preu_m2_usat_nominal_F012")
  for (camp in variacio_pp) {
    canvis[[paste0(camp, "_2015")]] <- x15[[camp]]
    canvis[[paste0(camp, "_2025")]] <- x25[[camp]]
    canvis[[paste0(camp, "_delta_pp")]] <- x25[[camp]] - x15[[camp]]
  }
  for (camp in variacio_per_mil) {
    canvis[[paste0(camp, "_2015")]] <- x15[[camp]]
    canvis[[paste0(camp, "_2025")]] <- x25[[camp]]
    canvis[[paste0(camp, "_delta_per_1000")]] <-
      x25[[camp]] - x15[[camp]]
  }
  for (camp in variacio_preus) {
    canvis[[paste0(camp, "_2015")]] <- x15[[camp]]
    canvis[[paste0(camp, "_2025")]] <- x25[[camp]]
    canvis[[paste0(camp, "_delta_eur_m2")]] <-
      x25[[camp]] - x15[[camp]]
    canvi <- rep(NA_real_, 73L)
    ok <- is.finite(x15[[camp]]) & x15[[camp]] > 0 &
          is.finite(x25[[camp]]) & x25[[camp]] > 0
    canvi[ok] <- 100 * (x25[[camp]][ok] / x15[[camp]][ok] - 1)
    canvis[[paste0(camp, "_variacio_nominal_pct")]] <- canvi
  }

  resum <- do.call(rbind, lapply(2015:2025, function(a) {
    z <- b[b$any == a, , drop = FALSE]
    data.frame(
      any = a, barris = nrow(z),
      disponibles_D1 = sum(!is.na(z$D1_25_39_pct)),
      disponibles_D2 = sum(!is.na(z$D2_cat5_16plus_pct)),
      disponibles_D4_per_1000_habitants =
        sum(!is.na(z$D4_unipersonals_adults_per_1000_habitants)),
      disponibles_D4_pct_domicilis =
        sum(!is.na(z$D4_unipersonals_adults_pct_domicilis)),
      disponibles_D6_lloguer_m2 =
        sum(!is.na(z$lloguer_m2_nominal_F011)),
      disponibles_D6_usat_m2 =
        sum(!is.na(z$preu_m2_usat_nominal_F012))
    )
  }))
  rownames(resum) <- NULL

  stopifnot(
    nrow(canvis) == 73L, nrow(resum) == 11L,
    all(resum$barris == 73L), all(resum$disponibles_D1 == 73L),
    sum(resum$disponibles_D4_pct_domicilis) == 466L,
    sum(resum$disponibles_D6_lloguer_m2) == 793L,
    sum(resum$disponibles_D6_usat_m2) == 783L
  )

  # Sortides reproduibles: si existeixen amb contingut diferent, aturar.
  escriure_csv <- function(d, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      anterior <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
      nou <- readLines(temporal, warn = FALSE, encoding = "UTF-8")
      if (!identical(anterior, nou)) stop("Resultat existent diferent: ", ruta)
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }

  ruta_b <- "resultats/taules/IND-01_01_indicadors_nucli_barri.csv"
  ruta_s <- "resultats/taules/IND-01_01_indicadors_D1_D2_sexe.csv"
  ruta_c <- "resultats/taules/IND-01_01_variacions_2015_2025.csv"
  ruta_r <- "metadades/IND-01_01_resum_cobertura.csv"
  escriure_csv(b, ruta_b)
  escriure_csv(s, ruta_s)
  escriure_csv(canvis, ruta_c)
  escriure_csv(resum, ruta_r)

  cat("IND-01.1 - INDICADORS DEL NUCLI D1, D2, D4 I D6\n")
  print(resum, row.names = FALSE)
  cat("\nCOBERTURA DEL CANVI 2015-2025\n")
  for (camp in c(variacio_pp, variacio_per_mil, variacio_preus)) {
    sufix <- if (camp %in% variacio_pp) "_delta_pp" else
      if (camp %in% variacio_preus) "_variacio_nominal_pct" else
        "_delta_per_1000"
    cat(camp, ": ",
        sum(!is.na(canvis[[paste0(camp, sufix)]])), "/73 barris\n", sep = "")
  }
  cat("\nResultats:\n", ruta_b, "\n", ruta_s, "\n", ruta_c,
      "\nCobertura: ", ruta_r,
      "\nVariacions de preus NOMINALS (IPC encara pendent).\n",
      "D4 per 1.000 habitants NO equival a % de domicilis.\n",
      "Sense imputacions ni modificacions dels originals.\n", sep = "")
})

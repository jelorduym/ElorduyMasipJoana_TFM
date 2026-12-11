# ============================================================
# ANA-01.1 - Analisi descriptiva i temporal dels indicadors
# Barcelona, 2015-2025. Barris (D1, D2, D3, D4, D6)
# i districtes (D5, en una taula separada).
# Entrades: quatre CSV validats d'IND-01.2.
# Metode: distribucions anuals i canvis 2015-2025 de parelles
# disponibles; sense imputacions, inferencia causal ni index.
# No modifica dades originals ni resultats precedents.
# ============================================================

local({
  anys <- 2015:2025
  rutes <- c(
    barris = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvis = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv",
    districtes = "resultats/taules/IND-01_02_indicadors_D5_districte.csv",
    canvis_d5 = "resultats/taules/IND-01_02_variacions_D5_districtes_2015_2025.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Falten entrades d'IND-01.2: ",
         paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  }
  llegir <- function(ruta) {
    read.csv(ruta, fileEncoding = "UTF-8-BOM",
             stringsAsFactors = FALSE, check.names = FALSE)
  }
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  b <- llegir(rutes["barris"])
  v <- llegir(rutes["canvis"])
  d <- llegir(rutes["districtes"])
  vd <- llegir(rutes["canvis_d5"])
  b$any <- as.integer(b$any)
  d$any <- as.integer(d$any)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  d$Codi_Districte <- codi2(d$Codi_Districte)
  vd$Codi_Districte <- codi2(vd$Codi_Districte)
  clau <- function(any, codi) paste(any, codi, sep = "|")
  stopifnot(nrow(b) == 803L, nrow(v) == 73L,
            nrow(d) == 110L, nrow(vd) == 10L,
            setequal(b$any, anys), setequal(d$any, anys),
            !anyDuplicated(clau(b$any, b$Codi_Barri)),
            !anyDuplicated(v$Codi_Barri),
            !anyDuplicated(clau(d$any, d$Codi_Districte)),
            !anyDuplicated(vd$Codi_Districte),
            all(table(b$any) == 73L),
            all(table(d$any) == 10L),
            setequal(b$Codi_Barri, sprintf("%02d", 1:73)),
            setequal(d$Codi_Districte, sprintf("%02d", 1:10)))

  # Les unitats i els canvis es defineixen explicitament: ni els
  # percentatges ni les taxes s'han de sumar entre territoris.
  indicadors <- data.frame(
    dimensio = c("D1", "D1", "D2", "D3", "D4", "D4", "D6", "D6"),
    indicador = c("Adults 25-39", "Adults 20-39", "Estudis categoria 5",
                  "Nascuts fora Espanya, 25-39",
                  "Domicilis unipersonals adults / habitants",
                  "Domicilis unipersonals adults / domicilis",
                  "Lloguer real per m2", "Compravenda usat real per m2"),
    camp = c("D1_25_39_pct", "D1_20_39_pct",
             "D2_cat5_16plus_pct", "D3_fora_Espanya_25_39_pct",
             "D4_unipersonals_adults_per_1000_habitants",
             "D4_unipersonals_adults_pct_domicilis",
             "lloguer_m2_real_2025_F011",
             "preu_m2_usat_real_2025_F012"),
    camp_canvi = c("D1_25_39_pct_delta_pp", "D1_20_39_pct_delta_pp",
                   "D2_cat5_16plus_pct_delta_pp",
                   "D3_fora_Espanya_25_39_pct_delta_pp",
                   "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
                   "D4_unipersonals_adults_pct_domicilis_delta_pp",
                   "lloguer_m2_real_2025_F011_variacio_real_pct",
                   "preu_m2_usat_real_2025_F012_variacio_real_pct"),
    unitat = c(rep("% poblacio", 4), "domicilis / 1000 habitants",
               "% domicilis", "EUR 2025 / m2 / mes", "EUR 2025 / m2"),
    unitat_canvi = c(rep("punts percentuals", 4),
                     "domicilis / 1000 habitants", "punts percentuals",
                     "% real 2015-2025", "% real 2015-2025"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(indicadors$camp %in% names(b)),
            all(indicadors$camp_canvi %in% names(v)),
            all(c("Nom_Barri", "Codi_Districte") %in% names(b)))

  resumir <- function(x) {
    x <- x[is.finite(x)]
    if (!length(x)) stop("Cap valor disponible per calcular el resum.")
    q <- unname(stats::quantile(x, c(0.25, 0.5, 0.75)))
    c(n = length(x), minim = min(x), p25 = q[1], mediana = q[2],
      p75 = q[3], maxim = max(x))
  }

  # Cada any: distribucio dels barris disponibles; sense ponderar.
  anual <- do.call(rbind, lapply(seq_len(nrow(indicadors)), function(i) {
    z <- indicadors[i, ]
    do.call(rbind, lapply(anys, function(a) {
      x <- b[[z$camp]][b$any == a]
      stopifnot(all(is.na(x) | is.finite(x)))
      data.frame(dimensio = z$dimensio, indicador = z$indicador,
                 any = a, unitat = z$unitat,
                 as.list(resumir(x)), stringsAsFactors = FALSE)
    }))
  }))
  rownames(anual) <- NULL
  stopifnot(nrow(anual) == 88L,
            sum(anual$n[anual$indicador == "Adults 25-39"]) == 803L,
            sum(anual$n[anual$indicador == "Estudis categoria 5"]) == 762L,
            sum(anual$n[anual$indicador == "Nascuts fora Espanya, 25-39"]) == 683L,
            sum(anual$n[anual$indicador == "Domicilis unipersonals adults / domicilis"]) == 466L,
            sum(anual$n[anual$indicador == "Lloguer real per m2"]) == 793L,
            sum(anual$n[anual$indicador == "Compravenda usat real per m2"]) == 783L)

  # Calcular els canvis per les MATEIXES parelles de barris amb
  # valor el 2015 i el 2025. No restar medianes anuals.
  b15 <- b[b$any == 2015L, , drop = FALSE]
  b25 <- b[b$any == 2025L, , drop = FALSE]
  b15 <- b15[match(v$Codi_Barri, b15$Codi_Barri), , drop = FALSE]
  b25 <- b25[match(v$Codi_Barri, b25$Codi_Barri), , drop = FALSE]
  stopifnot(!anyNA(b15$Codi_Barri), !anyNA(b25$Codi_Barri),
            identical(b15$Codi_Barri, v$Codi_Barri),
            identical(b25$Codi_Barri, v$Codi_Barri),
            identical(b15$Codi_Districte, b25$Codi_Districte))
  noms <- b25$Nom_Barri
  names(noms) <- b25$Codi_Barri
  canvis <- do.call(rbind, lapply(seq_len(nrow(indicadors)), function(i) {
    z <- indicadors[i, ]
    primer <- b15[[z$camp]]
    darrer <- b25[[z$camp]]
    x <- v[[z$camp_canvi]]
    stopifnot(is.numeric(primer), is.numeric(darrer), is.numeric(x))
    if (z$dimensio == "D6") {
      ok <- is.finite(primer) & is.finite(darrer) & primer > 0 & darrer > 0
      calculat <- rep(NA_real_, 73L)
      calculat[ok] <- 100 * (darrer[ok] / primer[ok] - 1)
    } else {
      calculat <- darrer - primer
    }
    stopifnot(identical(is.na(x), is.na(calculat)),
              all(abs(x[!is.na(x)] - calculat[!is.na(x)]) < 1e-7))
    s <- resumir(x)
    data.frame(dimensio = z$dimensio, indicador = z$indicador,
               unitat_canvi = z$unitat_canvi, as.list(s),
               augmenten = sum(x > 0, na.rm = TRUE),
               disminueixen = sum(x < 0, na.rm = TRUE),
               sense_canvi = sum(x == 0, na.rm = TRUE),
               absents = sum(is.na(x)), stringsAsFactors = FALSE)
  }))
  rownames(canvis) <- NULL
  stopifnot(nrow(canvis) == 8L,
            canvis$n[1] == 73L, canvis$n[3] == 68L,
            canvis$n[4] == 58L, canvis$n[5] == 73L,
            canvis$n[6] == 32L, canvis$n[7] == 73L,
            canvis$n[8] == 68L)

  extrems <- do.call(rbind, lapply(seq_len(nrow(indicadors)), function(i) {
    z <- indicadors[i, ]
    x <- v[[z$camp_canvi]]
    valid <- which(is.finite(x))
    superior <- utils::head(valid[order(-x[valid], v$Codi_Barri[valid])], 5L)
    inferior <- utils::head(valid[order(x[valid], v$Codi_Barri[valid])], 5L)
    indices <- c(superior, inferior)
    data.frame(dimensio = z$dimensio, indicador = z$indicador,
               extrem = rep(c("superior", "inferior"), each = 5L),
               Codi_Districte = b25$Codi_Districte[indices],
               Codi_Barri = v$Codi_Barri[indices],
               Nom_Barri = unname(noms[v$Codi_Barri[indices]]),
               valor_2015 = b15[[z$camp]][indices],
               valor_2025 = b25[[z$camp]][indices],
               canvi = x[indices], unitat_canvi = z$unitat_canvi,
               stringsAsFactors = FALSE)
  }))
  rownames(extrems) <- NULL
  stopifnot(nrow(extrems) == 80L)

  # D5 es descriu per separat, a escala dels 10 districtes.
  camps_d5 <- c("entrades_altres_districtes_per_1000_habitants",
                "sortides_altres_districtes_per_1000_habitants",
                "canvis_dins_districte_per_1000_habitants",
                "saldo_interdistrital_per_1000_habitants")
  stopifnot(all(camps_d5 %in% names(d)),
            all(c("Codi_Districte", "Nom_Districte") %in% names(vd)),
            all(tapply(d$saldo_interdistrital, d$any, sum) == 0))
  etiquetes_d5 <- c("Entrades d'altres districtes", "Sortides a altres districtes",
                     "Canvis interns al districte", "Saldo interdistrital")
  anual_d5 <- do.call(rbind, lapply(seq_along(camps_d5), function(i) {
    do.call(rbind, lapply(anys, function(a) {
      x <- d[[camps_d5[i]]][d$any == a]
      stopifnot(length(x) == 10L, all(is.finite(x)))
      data.frame(indicador = etiquetes_d5[i], any = a,
                 unitat = "moviments / 1000 habitants",
                 as.list(resumir(x)), stringsAsFactors = FALSE)
    }))
  }))
  rownames(anual_d5) <- NULL
  stopifnot(nrow(anual_d5) == 44L)
  d15 <- d[d$any == 2015L, , drop = FALSE]
  d25 <- d[d$any == 2025L, , drop = FALSE]
  d15 <- d15[match(vd$Codi_Districte, d15$Codi_Districte), , drop = FALSE]
  d25 <- d25[match(vd$Codi_Districte, d25$Codi_Districte), , drop = FALSE]
  stopifnot(identical(d15$Codi_Districte, vd$Codi_Districte),
            identical(d25$Codi_Districte, vd$Codi_Districte))
  canvis_d5 <- vd[c("Codi_Districte", "Nom_Districte")]
  for (camp in camps_d5) {
    anterior <- d15[[camp]]
    posterior <- d25[[camp]]
    calculat <- posterior - anterior
    camp_delta <- paste0(camp, "_delta")
    stopifnot(camp_delta %in% names(vd),
              all(abs(calculat - vd[[camp_delta]]) < 1e-7))
    canvis_d5[[camp_delta]] <- calculat
  }

  # Escriptura idempotent: no sobreescriure versions diferents.
  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      anterior <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
      nou <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
      if (!identical(anterior, nou)) stop("Fitxer existent diferent: ", ruta)
    } else if (!file.copy(tmp, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  sortides <- list(
    "resultats/taules/ANA-01_01_resum_anual_barris.csv" = anual,
    "resultats/taules/ANA-01_01_resum_canvis_barris_2015_2025.csv" = canvis,
    "resultats/taules/ANA-01_01_extrems_barris_2015_2025.csv" = extrems,
    "resultats/taules/ANA-01_01_resum_anual_D5_districtes.csv" = anual_d5,
    "resultats/taules/ANA-01_01_canvis_D5_districtes_2015_2025.csv" = canvis_d5
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("ANA-01.1 - PRIMERS RESULTATS DESCRIPTIUS I TEMPORALS\n")
  cat("\nDISTRIBUCIONS PER BARRI (2015 I 2025; MEDIANES NO PONDERADES)\n")
  veure <- anual[anual$any %in% c(2015L, 2025L),
                c("indicador", "any", "n", "mediana", "p25", "p75")]
  print(veure, row.names = FALSE, digits = 5)
  cat("\nCANVIS 2015-2025 SOBRE ELS MATEIXOS BARRIS DISPONIBLES\n")
  print(canvis[c("indicador", "n", "mediana", "p25", "p75",
                 "augmenten", "disminueixen", "absents")],
        row.names = FALSE, digits = 5)
  cat("\nD5: SALDO INTERDISTRICTAL 2015-2025 (TAXA PER 1000)\n")
  mostrar_d5 <- canvis_d5[c("Nom_Districte",
    "saldo_interdistrital_per_1000_habitants_delta")]
  print(mostrar_d5[order(mostrar_d5[[2]], decreasing = TRUE), ],
        row.names = FALSE, digits = 5)
  cat("\nRESULTATS\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("Nota: medianes per barri/districte NO ponderades; ",
      "els canvis son parells 2015-2025 (no diferencies de medianes).\n",
      "Les taxes D5 son moviments, no persones uniques.\n",
      "Cap imputacio, cap original o indicador previ modificat.\n", sep = "")
})

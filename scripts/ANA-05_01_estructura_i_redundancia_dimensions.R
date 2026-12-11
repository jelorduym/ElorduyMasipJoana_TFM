# ============================================================
# ANA-05.1 - Estructura multidimensional i redundancia
# TFM Barcelona 2015-2025. Escala: 73 barris.
# Esquema principal: D1 (25-39), D2, D3, D4 (per 1000), D6 (lloguer).
# Contrastos: D1 20-39 i D6 compravenda, sense duplicar dimensions.
# D5 resta a escala de districte i NO entra en aquest exercici.
# PCA: exploratoria sobre canvis estandarditzats, NO index ni pesos.
# No imputacions, no classificacio de gentrificacio, no causalitat.
# Originals i sortides precedents: nomes lectura.
# ============================================================

local({
  r_anual <- "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv"
  r_canvis <- "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv"
  stopifnot(file.exists(r_anual), file.exists(r_canvis))

  llegir <- function(ruta) {
    utils::read.csv(ruta, fileEncoding = "UTF-8-BOM",
                    stringsAsFactors = FALSE, check.names = FALSE)
  }
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  b <- llegir(r_anual)
  v <- llegir(r_canvis)
  b$any <- as.integer(as.character(b$any))
  b$Codi_Barri <- codi2(b$Codi_Barri)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  v$Codi_Districte <- codi2(v$Codi_Districte)
  stopifnot(
    nrow(b) == 803L, nrow(v) == 73L,
    !anyDuplicated(paste(b$any, b$Codi_Barri, sep = "|")),
    !anyDuplicated(v$Codi_Barri),
    setequal(b$any, 2015:2025),
    setequal(v$Codi_Barri, sprintf("%02d", 1:73)),
    all(table(b$any) == 73L)
  )

  # Una sola variable principal per dimensio (D1/D6 tenen alternatives).
  variables <- c(
    D1_25_39 = "D1_25_39_pct_delta_pp",
    D2_educacio = "D2_cat5_16plus_pct_delta_pp",
    D3_origen = "D3_fora_Espanya_25_39_pct_delta_pp",
    D4_unipersonals_per_1000 =
      "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
    D6_lloguer_real = "lloguer_m2_real_2025_F011_variacio_real_pct",
    D1_20_39_alternatiu = "D1_20_39_pct_delta_pp",
    D6_usat_real_alternatiu =
      "preu_m2_usat_real_2025_F012_variacio_real_pct"
  )
  stopifnot(all(variables %in% names(v)),
            all(vapply(v[unname(variables)], is.numeric, logical(1))))

  nucli <- c("D1_25_39", "D2_educacio", "D3_origen",
             "D4_unipersonals_per_1000", "D6_lloguer_real")
  cols_nucli <- unname(variables[nucli])
  mat_nucli <- as.matrix(v[cols_nucli])
  colnames(mat_nucli) <- nucli
  ok_nucli <- stats::complete.cases(mat_nucli)
  n_nucli <- sum(ok_nucli)

  # Mateixa mostra per comparar alternatives i no confondre
  # canvi de variable amb canvi del conjunt de barris.
  sis_cols <- c(cols_nucli,
                unname(variables["D6_usat_real_alternatiu"]))
  ok_sis <- stats::complete.cases(v[sis_cols])
  stopifnot(n_nucli >= 53L, n_nucli <= 73L,
            sum(ok_sis) == 53L,
            all(!ok_sis | ok_nucli),
            all(is.finite(mat_nucli[ok_nucli, , drop = FALSE])))

  # Codi i nom dels barris: no es generen puntuacions d'indicadors.
  b25 <- b[b$any == 2025L, , drop = FALSE]
  pos <- match(v$Codi_Barri, b25$Codi_Barri)
  stopifnot(!anyNA(pos),
            identical(v$Codi_Districte, b25$Codi_Districte[pos]),
            "Nom_Barri" %in% names(b25))
  cobertura <- data.frame(
    Codi_Districte = v$Codi_Districte,
    Codi_Barri = v$Codi_Barri,
    Nom_Barri = b25$Nom_Barri[pos],
    stringsAsFactors = FALSE
  )
  for (et in names(variables)) {
    cobertura[[paste0("disponible_", et)]] <-
      is.finite(v[[variables[[et]]]])
  }
  cobertura$mostra_comuna_5_dimensions <- ok_nucli
  cobertura$mostra_comuna_5_dimensions_i_D6_alternativa <- ok_sis

  # Correlacions de canvis: mostra comuna de les cinc dimensions.
  # Una matriu comuna evita que cada coeficient tingui n diferent.
  rho <- stats::cor(mat_nucli[ok_nucli, , drop = FALSE],
                    method = "spearman")
  parelles <- utils::combn(nucli, 2L)
  correlacions <- do.call(rbind, lapply(seq_len(ncol(parelles)), function(i) {
    a <- parelles[1L, i]
    codi <- parelles[2L, i]
    data.frame(indicador_1 = a, indicador_2 = codi,
               n_comu = n_nucli,
               rho_Spearman = unname(rho[a, codi]),
               abs_rho = abs(unname(rho[a, codi])),
               stringsAsFactors = FALSE)
  }))
  correlacions <- correlacions[order(-correlacions$abs_rho,
                                      correlacions$indicador_1), ]
  rownames(correlacions) <- NULL
  stopifnot(nrow(correlacions) == 10L,
            all(is.finite(correlacions$rho_Spearman)))

  # PCA diagnostica: els canvis tenen unitats diferents. Estandarditzar
  # a mitjana 0, desviacio tipica 1 en la mostra analitzada.
  # Els signes dels eixos de PCA son arbitraris. Les carregues
  # no es proposen com a pesos d'un index de gentrificacio.
  fer_pca <- function(d, files, nom) {
    x <- as.matrix(d[files, , drop = FALSE])
    stopifnot(ncol(x) == 5L, nrow(x) >= 20L,
              all(is.finite(x)),
              all(apply(x, 2L, stats::sd) > 0))
    p <- stats::prcomp(x, center = TRUE, scale. = TRUE)
    pes <- p$sdev^2
    fraccions <- pes / sum(pes)
    valors <- data.frame(
      model = nom, n_barris = nrow(x),
      component = paste0("CP", seq_along(fraccions)),
      variancia_explicada_pct = 100 * fraccions,
      variancia_acumulada_pct = 100 * cumsum(fraccions),
      stringsAsFactors = FALSE
    )
    files_carregues <- expand.grid(
      component = seq_len(ncol(p$rotation)),
      dimensio = colnames(x),
      stringsAsFactors = FALSE
    )
    val <- mapply(
      function(a, dimen) unname(p$rotation[dimen, a]),
      files_carregues$component, files_carregues$dimensio
    )
    carregues <- data.frame(
      model = nom, n_barris = nrow(x),
      component = paste0("CP", files_carregues$component),
      dimensio = files_carregues$dimensio,
      carrega = as.numeric(val),
      contribucio_a_component_pct = 100 * as.numeric(val)^2,
      stringsAsFactors = FALSE
    )
    stopifnot(nrow(valors) == 5L,
              nrow(carregues) == 25L,
              abs(sum(valors$variancia_explicada_pct) - 100) < 1e-8,
              all(abs(aggregate(contribucio_a_component_pct ~ component,
                                data = carregues,
                                FUN = sum)$contribucio_a_component_pct -
                        100) < 1e-8))
    list(variancia = valors, carregues = carregues,
         cp1 = unname(p$x[, 1L]), nom = nom)
  }
  x <- as.data.frame(mat_nucli)
  resultat_principal <- fer_pca(x, ok_nucli, "principal_5_dimensions")

  # Sensibilitat sobre les mateixes 53 unitats:
  # a) dues definicions D1; b) dues fonts de preus D6.
  comparar <- function(d1, d6, nom) {
    d <- data.frame(
      D1 = v[[variables[[d1]]]],
      D2 = v[[variables[["D2_educacio"]]]],
      D3 = v[[variables[["D3_origen"]]]],
      D4 = v[[variables[["D4_unipersonals_per_1000"]]]],
      D6 = v[[variables[[d6]]]]
    )
    fer_pca(d, ok_sis, nom)
  }
  models <- list(
    comparar("D1_25_39", "D6_lloguer_real",
             "comuna_53_principal"),
    comparar("D1_20_39_alternatiu", "D6_lloguer_real",
             "comuna_53_D1_20_39"),
    comparar("D1_25_39", "D6_usat_real_alternatiu",
             "comuna_53_D6_compravenda")
  )
  variancia <- do.call(rbind, c(
    list(resultat_principal$variancia),
    lapply(models, `[[`, "variancia")
  ))
  carregues <- do.call(rbind, c(
    list(resultat_principal$carregues),
    lapply(models, `[[`, "carregues")
  ))
  rownames(variancia) <- rownames(carregues) <- NULL

  ref <- models[[1L]]$cp1
  sensibilitat <- do.call(rbind, lapply(models, function(mod) {
    data.frame(
      model = mod$nom,
      n_barris = length(mod$cp1),
      variancia_CP1_pct = mod$variancia$variancia_explicada_pct[1L],
      variancia_CP1_CP2_pct =
        sum(mod$variancia$variancia_explicada_pct[1:2]),
      abs_rho_Spearman_CP1_amb_principal_mateixa_mostra =
        abs(unname(stats::cor(ref, mod$cp1, method = "spearman"))),
      stringsAsFactors = FALSE
    )
  }))
  stopifnot(nrow(sensibilitat) == 3L,
            all(sensibilitat$n_barris == 53L))

  # Control metodologic crucial: relacio del preu inicial amb
  # creixement percentual versus increment ABSOLUT en EUR/m2.
  camps_preus <- data.frame(
    indicador = c("lloguer", "compravenda_usat"),
    preu_inicial = c("lloguer_m2_real_2025_F011",
                     "preu_m2_usat_real_2025_F012"),
    delta_pct = c("lloguer_m2_real_2025_F011_variacio_real_pct",
                  "preu_m2_usat_real_2025_F012_variacio_real_pct"),
    delta_abs = c("lloguer_m2_real_2025_F011_delta_eur_m2_2025",
                  "preu_m2_usat_real_2025_F012_delta_eur_m2_2025"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(camps_preus$preu_inicial %in% names(b)),
            all(camps_preus$delta_pct %in% names(v)),
            all(camps_preus$delta_abs %in% names(v)))
  b15 <- b[b$any == 2015L, , drop = FALSE]
  b15 <- b15[match(v$Codi_Barri, b15$Codi_Barri), , drop = FALSE]
  stopifnot(nrow(b15) == 73L,
            identical(b15$Codi_Barri, v$Codi_Barri))
  correlacio_disponible <- function(a, x) {
    ok <- is.finite(a) & is.finite(x)
    stopifnot(sum(ok) >= 30L)
    c(n = sum(ok),
      rho = unname(stats::cor(a[ok], x[ok], method = "spearman")))
  }
  diagnostics_preu <- do.call(rbind, lapply(seq_len(nrow(camps_preus)),
                                             function(i) {
    z <- camps_preus[i, ]
    preu <- b15[[z$preu_inicial]]
    a <- correlacio_disponible(preu, v[[z$delta_pct]])
    c <- correlacio_disponible(preu, v[[z$delta_abs]])
    stopifnot(a[["n"]] == c[["n"]])
    data.frame(
      indicador = z$indicador, n = unname(a[["n"]]),
      rho_preu_inicial_vs_variacio_real_pct = unname(a[["rho"]]),
      rho_preu_inicial_vs_delta_eur_m2 = unname(c[["rho"]]),
      stringsAsFactors = FALSE
    )
  }))
  rownames(diagnostics_preu) <- NULL

  # Gravacio idempotent. Cap resultat anterior no se sobreescriu.
  escriure_csv <- function(d, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    utils::write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(temporal, warn = FALSE, encoding = "UTF-8"),
                     readLines(ruta, warn = FALSE, encoding = "UTF-8"))) {
        stop("CSV existent diferent, no sobreescrit: ", ruta)
      }
    } else if (!file.copy(temporal, ruta)) {
      stop("Error escrivint: ", ruta)
    }
  }
  sortides <- list(
    "resultats/taules/ANA-05_01_correlacions_5_dimensions.csv" = correlacions,
    "resultats/taules/ANA-05_01_PCA_variancia.csv" = variancia,
    "resultats/taules/ANA-05_01_PCA_carregues.csv" = carregues,
    "resultats/taules/ANA-05_01_sensibilitat_alternatives.csv" = sensibilitat,
    "resultats/taules/ANA-05_01_diagnostic_variacions_preus.csv" = diagnostics_preu,
    "metadades/ANA-05_01_cobertura_multidimensional.csv" = cobertura
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("ANA-05.1 - DIAGNOSTIC MULTIDIMENSIONAL (SENSE INDEX)\n")
  cat("Mostra principal de 5 dimensions: ", n_nucli,
      "/73 barris\n", sep = "")
  cat("Mostra fixa de sensibilitat, amb D6 alternativa: ",
      sum(ok_sis), "/73 barris\n", sep = "")
  cat("\nCORRELACIONS DE CANVIS, MATEIXA MOSTRA\n")
  print(correlacions[c("indicador_1", "indicador_2", "n_comu",
                        "rho_Spearman")], row.names = FALSE, digits = 4)
  cat("\nPCA EXPLORATORIA: VARIANCIA EXPLICADA\n")
  print(variancia[variancia$component %in% c("CP1", "CP2"),
                  c("model", "n_barris", "component",
                    "variancia_explicada_pct",
                    "variancia_acumulada_pct")],
        row.names = FALSE, digits = 5)
  cat("\nPCA: CARREGUES A CP1, MODEL PRINCIPAL\n")
  print(carregues[carregues$model == "principal_5_dimensions" &
                    carregues$component == "CP1",
                  c("dimensio", "carrega", "contribucio_a_component_pct")],
        row.names = FALSE, digits = 5)
  cat("\nSENSIBILITAT D1 I D6 SOBRE ELS MATEIXOS 53 BARRIS\n")
  print(sensibilitat, row.names = FALSE, digits = 5)
  cat("\nCONTROL D6: VARIACIO PERCENTUAL VS CANVI ABSOLUT\n")
  print(diagnostics_preu, row.names = FALSE, digits = 5)
  cat("\nSORTIDES:\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("PCA = estructura estadistica de la variacio, NO pesos d'index.\n")
  cat("No s'han calculat puntuacions de barris ni classificacions.\n")
  cat("D5 roman a escala de districte; originals i resultats previs intactes.\n")
})

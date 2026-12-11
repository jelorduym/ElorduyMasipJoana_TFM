# ============================================================
# ANA-02.2 - Contrastos territorials dels canvis 2015-2025
# Escala: 73 barris, agrupats descriptivament en 10 districtes.
# D5 es manté a escala de districte i NO s'imputa als barris.
# Entrades: IND-01.2 i resum cartogràfic ANA-02.1.
# Sense índex, rànquing de gentrificació ni hipòtesis causals.
# Fitxers originals, metadades i mapes preexistents: només lectura.
# ============================================================

local({
  arxius <- c(
    barri = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvi = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv",
    mapa = "resultats/taules/ANA-02_01_resum_mapes.csv",
    d5 = "resultats/taules/IND-01_02_variacions_D5_districtes_2015_2025.csv"
  )
  if (!all(file.exists(arxius))) {
    stop("Falten entrades: ", paste(names(arxius)[!file.exists(arxius)],
                                     collapse = ", "))
  }
  llegir <- function(ruta) read.csv(ruta, fileEncoding = "UTF-8-BOM",
                                     stringsAsFactors = FALSE,
                                     check.names = FALSE)
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  b <- llegir(arxius["barri"])
  v <- llegir(arxius["canvi"])
  m <- llegir(arxius["mapa"])
  d5 <- llegir(arxius["d5"])
  b$any <- as.integer(b$any)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  v$Codi_Districte <- codi2(v$Codi_Districte)
  d5$Codi_Districte <- codi2(d5$Codi_Districte)
  stopifnot(nrow(b) == 803L, nrow(v) == 73L, nrow(m) == 7L,
            nrow(d5) == 10L,
            all(table(b$any) == 73L),
            !anyDuplicated(paste(b$any, b$Codi_Barri, sep = "|")),
            !anyDuplicated(v$Codi_Barri),
            !anyDuplicated(d5$Codi_Districte),
            setequal(v$Codi_Barri, sprintf("%02d", 1:73)))

  # Recuperar noms i districtes de la base de barris ja integrada.
  b2025 <- b[b$any == 2025L, , drop = FALSE]
  pos <- match(v$Codi_Barri, b2025$Codi_Barri)
  stopifnot(!anyNA(pos),
            all(c("Nom_Barri", "Nom_Districte") %in% names(b2025)),
            identical(v$Codi_Districte, b2025$Codi_Districte[pos]))
  v$Nom_Barri <- as.character(b2025$Nom_Barri[pos])
  v$Nom_Districte <- as.character(b2025$Nom_Districte[pos])
  stopifnot(!anyNA(v$Nom_Barri), !anyNA(v$Nom_Districte))

  # Exactament els sis indicadors utilitzats en els mapes de canvi de barri.
  definicions <- data.frame(
    dimensio = c("D1", "D2", "D3", "D4", "D6", "D6"),
    indicador = c("D1_25_39", "D2_educacio", "D3_origen",
                  "D4_unipersonals", "D6_lloguer_real", "D6_usat_real"),
    camp = c("D1_25_39_pct_delta_pp",
             "D2_cat5_16plus_pct_delta_pp",
             "D3_fora_Espanya_25_39_pct_delta_pp",
             "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
             "lloguer_m2_real_2025_F011_variacio_real_pct",
             "preu_m2_usat_real_2025_F012_variacio_real_pct"),
    unitat = c(rep("punts percentuals", 3L),
               "domicilis / 1000 habitants", rep("% de variació real", 2L)),
    stringsAsFactors = FALSE
  )
  stopifnot(all(definicions$camp %in% names(v)),
            all(vapply(v[definicions$camp], is.numeric, logical(1))))

  # Qualitat de les etiquetes dels mapes: 73/10 - n_canvi és manca
  # de dada comparable, NO absència d'evolució temporal.
  camps_m <- c("dimensio", "indicador", "escala", "n_2015", "n_2025",
               "n_canvi", "n_sense_canvi")
  stopifnot(all(camps_m %in% names(m)),
            all(m$escala %in% c("barri", "districte")))
  total <- ifelse(m$escala == "barri", 73L, 10L)
  no_disp <- total - m$n_canvi
  stopifnot(all(!is.na(no_disp) & no_disp >= 0L),
            all(m$n_sense_canvi == no_disp))
  m$n_sense_canvi_original <- m$n_sense_canvi
  m$n_sense_canvi <- NULL
  m$n_canvi_no_disponible <- no_disp
  m$nota <- "No disponible = no hi ha parella comparable; NO vol dir canvi zero"

  # Districtes: les medianes dels canvis dels barris són descriptives,
  # no equivalen al canvi dels agregats del districte.
  grups <- unique(v[c("Codi_Districte", "Nom_Districte")])
  grups <- grups[order(grups$Codi_Districte), , drop = FALSE]
  stopifnot(nrow(grups) == 10L,
            !anyDuplicated(grups$Codi_Districte),
            setequal(grups$Codi_Districte, sprintf("%02d", 1:10)))
  resum <- do.call(rbind, lapply(seq_len(nrow(definicions)), function(i) {
    info <- definicions[i, ]
    do.call(rbind, lapply(seq_len(nrow(grups)), function(j) {
      districte <- grups$Codi_Districte[j]
      x <- v[[info$camp]][v$Codi_Districte == districte]
      n <- length(x)
      valid <- x[is.finite(x)]
      q <- if (length(valid)) unname(stats::quantile(valid,
                        probs = c(0.25, 0.5, 0.75))) else rep(NA_real_, 3L)
      data.frame(dimensio = info$dimensio,
                 indicador = info$indicador,
                 unitat_canvi = info$unitat,
                 Codi_Districte = districte,
                 Nom_Districte = grups$Nom_Districte[j],
                 n_barris_districte = n,
                 n_canvi_disponible = length(valid),
                 n_canvi_no_disponible = n - length(valid),
                 mediana_canvi = q[2L], p25 = q[1L], p75 = q[3L],
                 n_augmenten = sum(valid > 0),
                 n_disminueixen = sum(valid < 0),
                 n_sense_variacio = sum(valid == 0),
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(resum) <- NULL
  stopifnot(nrow(resum) == 60L,
            all(resum$n_canvi_disponible +
                  resum$n_canvi_no_disponible == resum$n_barris_districte),
            all(resum$n_augmenten + resum$n_disminueixen +
                  resum$n_sense_variacio == resum$n_canvi_disponible),
            all(tapply(resum$n_barris_districte,
                       resum$indicador, sum) == 73L))
  n_esperats <- c(D1_25_39 = 73L, D2_educacio = 68L,
                  D3_origen = 58L, D4_unipersonals = 73L,
                  D6_lloguer_real = 73L, D6_usat_real = 68L)
  n_trobats <- tapply(resum$n_canvi_disponible, resum$indicador, sum)
  stopifnot(identical(as.integer(n_trobats[names(n_esperats)]),
                      unname(n_esperats)))

  # Matriu de cobertura per districte i variable: no estàndard de
  # gentrificació ni puntuació conjunta de transformació.
  cobertura <- unique(v[c("Codi_Districte", "Nom_Districte")])
  cobertura <- cobertura[order(cobertura$Codi_Districte), , drop = FALSE]
  cobertura$n_barris <- vapply(cobertura$Codi_Districte,
                              function(d) sum(v$Codi_Districte == d), integer(1))
  for (i in seq_len(nrow(definicions))) {
    info <- definicions[i, ]
    cobertura[[paste0("n_", info$indicador)]] <- vapply(
      cobertura$Codi_Districte,
      function(d) sum(is.finite(v[[info$camp]][v$Codi_Districte == d])),
      integer(1))
  }
  stopifnot(nrow(cobertura) == 10L, sum(cobertura$n_barris) == 73L)

  # Contrastar amb D5 sense propagar-lo a la base dels barris.
  camp_d5 <- "saldo_interdistrital_per_1000_habitants_delta"
  stopifnot(camp_d5 %in% names(d5))
  d5 <- d5[match(cobertura$Codi_Districte, d5$Codi_Districte), , drop = FALSE]
  stopifnot(!anyNA(d5$Codi_Districte),
            identical(d5$Codi_Districte, cobertura$Codi_Districte),
            all(is.finite(d5[[camp_d5]])))
  d5_context <- d5[c("Codi_Districte", "Nom_Districte", camp_d5)]
  d5_context$escala <- "districte"

  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                     readLines(ruta, warn = FALSE, encoding = "UTF-8"))) {
        stop("Resultat anterior diferent (no sobreescrit): ", ruta)
      }
    } else if (!file.copy(tmp, ruta)) stop("Error escrivint: ", ruta)
  }
  sortides <- list(
    "resultats/taules/ANA-02_02_resum_mapes_etiquetes.csv" = m,
    "resultats/taules/ANA-02_02_canvis_barris_per_districte.csv" = resum,
    "metadades/ANA-02_02_cobertura_barris_per_districte.csv" = cobertura,
    "resultats/taules/ANA-02_02_context_D5_districtes.csv" = d5_context
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("ANA-02.2 - CONTRASTOS TERRITORIALS 2015-2025\n")
  cat("Resum: 60 combinacions indicador-districte (6 x 10).\n")
  cat("Canvis per indicador (suma dels barris disponibles):\n")
  print(data.frame(indicador = names(n_trobats),
                   n = as.integer(n_trobats)), row.names = FALSE)
  cat("\nCOBERTURA PER DISTRICTE\n")
  print(cobertura, row.names = FALSE)
  cat("\nMEDIANES DE CANVI DE BARRI (D2 I LLOGUER REAL)\n")
  mostra <- resum[resum$indicador %in%
                    c("D2_educacio", "D6_lloguer_real"),
                  c("indicador", "Nom_Districte", "n_canvi_disponible",
                    "mediana_canvi")]
  print(mostra, row.names = FALSE, digits = 5L)
  cat("\nETIQUETA CORREGIDA: n_canvi_no_disponible, no 'sense canvi'.\n")
  cat("La geometria GEO002 no té vigència temporal demostrada.\n")
  cat("Aquests resultats NO classifiquen barris com a gentrificats.\n")
  cat("\nSORTIDES:\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("Sense originals ni resultats precedents modificats.\n")
})

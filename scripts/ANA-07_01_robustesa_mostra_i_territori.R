# ============================================================
# ANA-07.1 - Robustesa de la mostra comuna i dependencia territorial
# TFM Barcelona, 2015-2025 (73 barris, 10 districtes)
# Preguntes: la mostra completa de 53 barris es representativa?
# Les associacions descriptives depenen d'un districte concret?
# Entrades: IND-01.2 i cobertura ANA-05.1.
# No imputa, no crea index, no classifica barris ni prova causalitat.
# Fitxers originals i resultats anteriors: nomes lectura.
# ============================================================

local({
  rutes <- c(
    barri = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvi = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv",
    cobertura = "metadades/ANA-05_01_cobertura_multidimensional.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Falten entrades: ",
         paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  }
  llegir <- function(ruta) {
    utils::read.csv(ruta, fileEncoding = "UTF-8-BOM",
                    stringsAsFactors = FALSE, check.names = FALSE)
  }
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }

  b <- llegir(rutes["barri"])
  v <- llegir(rutes["canvi"])
  c5 <- llegir(rutes["cobertura"])
  b$any <- as.integer(b$any)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  v$Codi_Barri <- codi2(v$Codi_Barri)
  v$Codi_Districte <- codi2(v$Codi_Districte)
  c5$Codi_Barri <- codi2(c5$Codi_Barri)
  c5$Codi_Districte <- codi2(c5$Codi_Districte)

  stopifnot(nrow(b) == 803L, nrow(v) == 73L, nrow(c5) == 73L,
            all(table(b$any) == 73L),
            !anyDuplicated(paste(b$any, b$Codi_Barri, sep = "|")),
            !anyDuplicated(v$Codi_Barri), !anyDuplicated(c5$Codi_Barri),
            setequal(v$Codi_Barri, sprintf("%02d", 1:73)),
            setequal(c5$Codi_Barri, v$Codi_Barri),
            "mostra_comuna_5_dimensions" %in% names(c5))

  b15 <- b[b$any == 2015L, , drop = FALSE]
  b25 <- b[b$any == 2025L, , drop = FALSE]
  b15 <- b15[match(v$Codi_Barri, b15$Codi_Barri), , drop = FALSE]
  b25 <- b25[match(v$Codi_Barri, b25$Codi_Barri), , drop = FALSE]
  c5 <- c5[match(v$Codi_Barri, c5$Codi_Barri), , drop = FALSE]
  stopifnot(identical(b15$Codi_Barri, v$Codi_Barri),
            identical(b25$Codi_Barri, v$Codi_Barri),
            identical(c5$Codi_Barri, v$Codi_Barri),
            identical(b15$Codi_Districte, v$Codi_Districte),
            identical(b25$Codi_Districte, v$Codi_Districte),
            identical(c5$Codi_Districte, v$Codi_Districte),
            all(c("Nom_Barri", "Nom_Districte") %in% names(b25)))

  # Definicio principal exacta d'ANA-05.1 (sense duplicar dimensions).
  camps <- c(
    D1_25_39 = "D1_25_39_pct_delta_pp",
    D2_educacio = "D2_cat5_16plus_pct_delta_pp",
    D3_origen = "D3_fora_Espanya_25_39_pct_delta_pp",
    D4_unipersonals = "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
    D6_lloguer_real = "lloguer_m2_real_2025_F011_variacio_real_pct"
  )
  stopifnot(all(unname(camps) %in% names(v)),
            all(vapply(v[unname(camps)], is.numeric, logical(1))))
  mat <- v[unname(camps)]
  names(mat) <- names(camps)
  comuna <- stats::complete.cases(mat)
  inclosa <- as.logical(c5$mostra_comuna_5_dimensions)
  stopifnot(!anyNA(inclosa),
            identical(unname(comuna), unname(inclosa)),
            sum(comuna) == 53L, sum(!comuna) == 20L)

  # 1. Composicio territorial de la mostra i dels barris exclosos.
  districtes <- unique(b25[c("Codi_Districte", "Nom_Districte")])
  districtes <- districtes[order(districtes$Codi_Districte), , drop = FALSE]
  stopifnot(nrow(districtes) == 10L)
  resum_districtes <- do.call(rbind, lapply(seq_len(nrow(districtes)), function(i) {
    d <- districtes$Codi_Districte[i]
    ok <- v$Codi_Districte == d
    n <- sum(ok)
    n_com <- sum(ok & comuna)
    data.frame(Codi_Districte = d,
               Nom_Districte = districtes$Nom_Districte[i],
               n_barris = n, n_mostra_comuna = n_com,
               n_fora_mostra_comuna = n - n_com,
               pct_barris_mostra_comuna = 100 * n_com / n,
               stringsAsFactors = FALSE)
  }))
  rownames(resum_districtes) <- NULL
  stopifnot(sum(resum_districtes$n_barris) == 73L,
            sum(resum_districtes$n_mostra_comuna) == 53L,
            sum(resum_districtes$n_fora_mostra_comuna) == 20L)

  disponibilitat <- data.frame(
    Codi_Districte = v$Codi_Districte,
    Codi_Barri = v$Codi_Barri,
    Nom_Barri = b25$Nom_Barri,
    Nom_Districte = b25$Nom_Districte,
    mostra_comuna_5_dimensions = comuna,
    stringsAsFactors = FALSE
  )
  for (camp in names(mat)) {
    disponibilitat[[paste0("disponible_", camp)]] <- is.finite(mat[[camp]])
  }

  # 2. Contrast de medianes: mostra de cada variable, mostra comuna
  # i (quan existeixin valors) barris fora de la mostra comuna.
  # Aquest exercici no corregeix el biaix de seleccio: el documenta.
  opcions <- data.frame(
    indicador = c(names(camps),
                  "D1_20_39_alternatiu", "D6_usat_real_alternatiu",
                  "D4_pct_domicilis_alternatiu"),
    camp = c(unname(camps),
             "D1_20_39_pct_delta_pp",
             "preu_m2_usat_real_2025_F012_variacio_real_pct",
             "D4_unipersonals_adults_pct_domicilis_delta_pp"),
    stringsAsFactors = FALSE
  )
  stopifnot(all(opcions$camp %in% names(v)))
  mediana <- function(x) {
    x <- x[is.finite(x)]
    if (length(x)) stats::median(x) else NA_real_
  }
  comparacio <- do.call(rbind, lapply(seq_len(nrow(opcions)), function(i) {
    et <- opcions$indicador[i]
    x <- v[[opcions$camp[i]]]
    stopifnot(is.numeric(x))
    n_total <- sum(is.finite(x))
    n_com <- sum(is.finite(x) & comuna)
    n_ext <- sum(is.finite(x) & !comuna)
    data.frame(indicador = et,
               n_tots_disponibles = n_total,
               n_mostra_comuna = n_com,
               n_fora_mostra = n_ext,
               mediana_tots = mediana(x),
               mediana_mostra_comuna = mediana(x[comuna]),
               mediana_fora_mostra = mediana(x[!comuna]),
               diferencia_mostra_comuna_menys_tots =
                 mediana(x[comuna]) - mediana(x),
               stringsAsFactors = FALSE)
  }))
  rownames(comparacio) <- NULL
  stopifnot(nrow(comparacio) == 8L,
            all(comparacio$n_tots_disponibles ==
                  comparacio$n_mostra_comuna + comparacio$n_fora_mostra),
            all(comparacio$n_mostra_comuna[1:5] == 53L))

  # 3. Analisi d'influencia: correlacions descriptives eliminant,
  # d'una en una, les observacions de cadascun dels 10 districtes.
  # No son tests de significacio ni correccions espacials.
  parelles <- list(
    c("D3_origen", "D6_lloguer_real"),
    c("D2_educacio", "D6_lloguer_real"),
    c("D1_25_39", "D4_unipersonals"),
    c("D3_origen", "D4_unipersonals")
  )
  rho <- function(x, y) {
    if (length(x) < 3L || stats::sd(x) == 0 || stats::sd(y) == 0)
      return(NA_real_)
    unname(stats::cor(x, y, method = "spearman"))
  }
  influencia <- do.call(rbind, lapply(parelles, function(par) {
    base <- which(comuna)
    rho_comu <- rho(mat[[par[1L]]][base], mat[[par[2L]]][base])
    do.call(rbind, lapply(seq_len(nrow(districtes)), function(i) {
      d <- districtes$Codi_Districte[i]
      ids <- base[v$Codi_Districte[base] != d]
      stopifnot(length(ids) >= 30L)
      data.frame(indicador_1 = par[1L],
                 indicador_2 = par[2L],
                 districte_exclos = districtes$Nom_Districte[i],
                 n_barris = length(ids),
                 n_barris_exclosos = length(base) - length(ids),
                 rho_mostra_comuna = rho_comu,
                 rho_sense_districte =
                   rho(mat[[par[1L]]][ids], mat[[par[2L]]][ids]),
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(influencia) <- NULL
  stopifnot(nrow(influencia) == 40L,
            all(is.finite(influencia$rho_sense_districte)))

  resum_influencia <- do.call(rbind, lapply(parelles, function(par) {
    z <- influencia[influencia$indicador_1 == par[1L] &
                      influencia$indicador_2 == par[2L], ]
    data.frame(indicador_1 = par[1L], indicador_2 = par[2L],
               n_mostra_comuna = 53L,
               rho_mostra_comuna = z$rho_mostra_comuna[1L],
               rho_min_sense_un_districte = min(z$rho_sense_districte),
               rho_max_sense_un_districte = max(z$rho_sense_districte),
               nombre_canvis_signe =
                 sum(sign(z$rho_sense_districte) !=
                       sign(z$rho_mostra_comuna)),
               stringsAsFactors = FALSE)
  }))
  rownames(resum_influencia) <- NULL
  stopifnot(nrow(resum_influencia) == 4L)

  # 4. Resultats nous, idempotents. Originals i altres taules intactes.
  escriure_csv <- function(d, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      abans <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
      ara <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
      if (!identical(abans, ara)) {
        stop("Resultat existent diferent; no es sobreescriu: ", ruta)
      }
    } else if (!file.copy(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  sortides <- list(
    "resultats/taules/ANA-07_01_mostra_comuna_per_districte.csv" =
      resum_districtes,
    "resultats/taules/ANA-07_01_mediana_mostra_comuna_vs_tots.csv" =
      comparacio,
    "resultats/taules/ANA-07_01_influencia_districtes_correlacions.csv" =
      influencia,
    "resultats/taules/ANA-07_01_resum_influencia_districtes.csv" =
      resum_influencia,
    "metadades/ANA-07_01_disponibilitat_barris.csv" =
      disponibilitat
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("ANA-07.1 - ROBUSTESA DE LA MOSTRA I DEL TERRITORI\n")
  cat("Mostra principal:", sum(comuna), "/73 barris; fora:",
      sum(!comuna), "/73.\n")
  cat("\nCOBERTURA DE LA MOSTRA COMUNA PER DISTRICTE\n")
  print(resum_districtes, row.names = FALSE, digits = 5)
  cat("\nMEDIANES DELS CANVIS: TOTS ELS DISPONIBLES VS MOSTRA COMUNA\n")
  print(comparacio, row.names = FALSE, digits = 5)
  cat("\nINFLUENCIA D'EXCLOURE CADA DISTRICTE\n")
  print(resum_influencia, row.names = FALSE, digits = 5)
  cat("\nFITXERS\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("Aquesta analisi no resol per si sola la manca de dades;",
      " en documenta els possibles efectes.\n",
      "Sense index compost, puntuacions o classificacions de barris.\n",
      "D5 continua separada a escala de districte.\n",
      "Fitxers precedents i originals intactes.\n", sep = "")
})

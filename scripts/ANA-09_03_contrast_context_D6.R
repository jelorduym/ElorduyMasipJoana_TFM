# ============================================================
# ANA-09.3 - Contrastos exploratoris: F013, F003 i D6
# Barris, per codis oficials; sense imputacions ni causalitat.
# 2015-2025 per F013 i lloguer; 2015-2023 per F003.
# Dependencia: executar ANA-09.1 i ANA-09.2 i tenir IND-01.2.
# No modifica les analisis definitives de M3.
# ============================================================

local({
  llegir <- function(ruta) {
    stopifnot(file.exists(ruta))
    read.csv(ruta, fileEncoding = "UTF-8-BOM",
             stringsAsFactors = FALSE, check.names = FALSE)
  }
  codi2 <- function(z) sprintf("%02d", as.integer(z))
  escriure_csv_segur <- function(d, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(pattern = "ANA09_", tmpdir = dirname(ruta), fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      md5 <- unname(as.character(tools::md5sum(c(ruta, tmp))))
      if (!identical(md5[1L], md5[2L])) {
        stop("La sortida ja existeix i es diferent: ", ruta,
             ". No es sobreescriu automaticament.")
      }
    } else if (!file.rename(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }

  a <- llegir("resultats/taules/ANA-09_01_F013_serie_anual.csv")
  r <- llegir("resultats/taules/ANA-09_02_F003_renda_ponderada_anual.csv")
  b <- llegir("resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv")
  a <- a[a$escala == "barris", , drop = FALSE]
  r <- r[r$escala == "barris", , drop = FALSE]
  stopifnot(nrow(a) == 803L, nrow(r) == 657L, nrow(b) == 803L,
            all(c("Codi_Barri", "any") %in% names(b)),
            "lloguer_m2_real_2025_F011" %in% names(b))
  for (nom in c("a", "r", "b")) {
    d <- get(nom)
    d$Codi_Barri <- codi2(d$Codi_Barri)
    d$any <- as.integer(d$any)
    stopifnot(!anyDuplicated(paste(d$any, d$Codi_Barri, sep = "|")),
              setequal(unique(d$Codi_Barri), sprintf("%02d", 1:73)))
    assign(nom, d)
  }
  buscar <- function(d, any_ref, camp) {
    x <- d[d$any == any_ref, , drop = FALSE]
    stopifnot(nrow(x) == 73L, camp %in% names(x))
    idx <- match(sprintf("%02d", 1:73), x$Codi_Barri)
    stopifnot(!anyNA(idx))
    as.numeric(x[[camp]][idx])
  }
  codis <- sprintf("%02d", 1:73)
  noms <- b$Nom_Barri[b$any == 2015L]
  names(noms) <- b$Codi_Barri[b$any == 2015L]
  districtes <- b$Codi_Districte[b$any == 2015L]
  names(districtes) <- b$Codi_Barri[b$any == 2015L]
  stopifnot(length(noms) == 73L, !anyNA(noms[codis]),
            !anyNA(districtes[codis]))

  a15 <- buscar(a, 2015L, "pes_atur_mitjana_anual_pct")
  a23 <- buscar(a, 2023L, "pes_atur_mitjana_anual_pct")
  a25 <- buscar(a, 2025L, "pes_atur_mitjana_anual_pct")
  r15 <- buscar(r, 2015L, "renda_per_capita_ponderada_real_2025_eur")
  r23 <- buscar(r, 2023L, "renda_per_capita_ponderada_real_2025_eur")
  l15 <- buscar(b, 2015L, "lloguer_m2_real_2025_F011")
  l23 <- buscar(b, 2023L, "lloguer_m2_real_2025_F011")
  l25 <- buscar(b, 2025L, "lloguer_m2_real_2025_F011")
  canvi <- function(x, y) {
    out <- rep(NA_real_, length(x))
    ok <- is.finite(x) & is.finite(y) & x > 0 & y > 0
    out[ok] <- 100 * (y[ok] / x[ok] - 1)
    out
  }
  contrast <- data.frame(
    Codi_Barri = codis, Nom_Barri = unname(noms[codis]),
    Codi_Districte = codi2(districtes[codis]),
    atur_2015_pct = a15,
    atur_2023_pct = a23,
    atur_2025_pct = a25,
    atur_canvi_2015_2023_pp = a23 - a15,
    atur_canvi_2015_2025_pp = a25 - a15,
    renda_real_2015_eur = r15,
    renda_real_2023_eur = r23,
    renda_canvi_real_2015_2023_pct = canvi(r15, r23),
    lloguer_real_2015_eur_m2 = l15,
    lloguer_real_2023_eur_m2 = l23,
    lloguer_real_2025_eur_m2 = l25,
    lloguer_canvi_real_2015_2023_pct = canvi(l15, l23),
    lloguer_canvi_real_2015_2025_pct = canvi(l15, l25),
    stringsAsFactors = FALSE
  )
  stopifnot(nrow(contrast) == 73L,
            sum(is.finite(contrast$lloguer_canvi_real_2015_2025_pct)) == 73L,
            sum(is.finite(contrast$lloguer_canvi_real_2015_2023_pct)) == 71L)

  parelles <- list(
    c("atur_2015_pct", "lloguer_canvi_real_2015_2025_pct"),
    c("atur_canvi_2015_2025_pp", "lloguer_canvi_real_2015_2025_pct"),
    c("renda_real_2015_eur", "lloguer_canvi_real_2015_2025_pct"),
    c("renda_canvi_real_2015_2023_pct", "lloguer_canvi_real_2015_2023_pct"),
    c("atur_2015_pct", "renda_real_2015_eur"),
    c("atur_canvi_2015_2023_pp", "renda_canvi_real_2015_2023_pct"),
    c("atur_canvi_2015_2023_pp", "lloguer_canvi_real_2015_2023_pct")
  )
  resum <- do.call(rbind, lapply(parelles, function(noms_camps) {
    x <- contrast[[noms_camps[1L]]]
    y <- contrast[[noms_camps[2L]]]
    ok <- is.finite(x) & is.finite(y)
    stopifnot(sum(ok) >= 20L)
    data.frame(camp_x = noms_camps[1L], camp_y = noms_camps[2L],
               n = sum(ok), rho_spearman = stats::cor(x[ok], y[ok],
                                                   method = "spearman"),
               stringsAsFactors = FALSE)
  }))
  rownames(resum) <- NULL
  ruta_b <- "resultats/taules/ANA-09_03_contrast_context_D6_barris.csv"
  ruta_r <- "resultats/taules/ANA-09_03_correlacions_exploratories.csv"
  escriure_csv_segur(contrast, ruta_b)
  escriure_csv_segur(resum, ruta_r)
  cat("ANA-09.3 | Contrastos exploratoris en 73 barris.\n")
  print(resum, row.names = FALSE)
  cat("Sortides:\n", ruta_b, "\n", ruta_r, "\n")
  cat("Correlacions descriptives: no inferencia causal.\n")
})

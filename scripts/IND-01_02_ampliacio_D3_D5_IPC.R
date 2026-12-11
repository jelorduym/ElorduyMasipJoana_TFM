# ============================================================
# IND-01.2 - Ampliacio dels indicadors: D3, D5 i IPC de D6
# Barcelona, 2015-2025. D1/D2/D3/D4/D6 a escala de barri;
# D5 a escala de districte. No s'atribueix D5 als barris.
# D3: percentatge de 25-39 anys nascuts fora d'Espanya.
# D5: fluxos entre districtes, saldo i taxes per 1.000 habitants.
# D6: preus nominals i reals en euros constants de 2025
#     mitjancant l'IPC general anual de Barcelona província.
# Entrades: IND-01.1, INT-01.2, INT-01.4, INT-01.5 i F017.
# No modifica fitxers originals ni resultats precedents.
# ============================================================

local({
  anys <- 2015:2025
  rutes <- c(
    ind_b = "resultats/taules/IND-01_01_indicadors_nucli_barri.csv",
    ind_s = "resultats/taules/IND-01_01_indicadors_D1_D2_sexe.csv",
    canvi = "resultats/taules/IND-01_01_variacions_2015_2025.csv",
    b3 = "dades/intermedies/INT-01_04_components_D1_D2_D3_D4_D6_barri.rds",
    s3 = "dades/intermedies/INT-01_04_components_D3_sexe.rds",
    s_dem = "dades/intermedies/INT-01_02_components_D1_D2_sexe.rds",
    d5 = "dades/intermedies/INT-01_05_components_D5_districte_any.rds",
    d5s = "dades/intermedies/INT-01_05_components_D5_districte_any_sexe.rds",
    reg_ipc = "metadades/registre_procedencia_F017.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Entrades absents: ",
         paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  }
  llegir_csv <- function(ruta) {
    read.csv(ruta, fileEncoding = "UTF-8-BOM", check.names = FALSE,
             stringsAsFactors = FALSE)
  }
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  preparar <- function(d, detall_sexe = FALSE) {
    camps <- c("any", "Codi_Districte", "Codi_Barri",
               if (detall_sexe) "SEXE")
    stopifnot(all(camps %in% names(d)))
    d$any <- as.integer(as.character(d$any))
    d$Codi_Districte <- codi2(d$Codi_Districte)
    d$Codi_Barri <- codi2(d$Codi_Barri)
    if (detall_sexe) d$SEXE <- as.character(d$SEXE)
    stopifnot(all(d$any %in% anys), !anyNA(d[camps]))
    d
  }
  clau <- function(d, sexe = FALSE) {
    camps <- c("any", "Codi_Barri", if (sexe) "SEXE")
    do.call(paste, c(d[camps], sep = "|"))
  }
  clau_d <- function(d, sexe = FALSE) {
    camps <- c("any", "Codi_Districte", if (sexe) "SEXE")
    do.call(paste, c(d[camps], sep = "|"))
  }
  igual_numeric <- function(a, b) {
    length(a) == length(b) &&
      all(is.na(a) == is.na(b)) &&
      all(abs(a[!is.na(a)] - b[!is.na(b)]) < 1e-8)
  }
  taxa_mil <- function(n, pop) {
    stopifnot(length(n) == length(pop), all(is.finite(pop) & pop > 0),
              all(is.finite(n)))
    1000 * n / pop
  }

  b <- preparar(llegir_csv(rutes["ind_b"]))
  s <- preparar(llegir_csv(rutes["ind_s"]), TRUE)
  b3 <- preparar(readRDS(rutes["b3"]))
  s3 <- preparar(readRDS(rutes["s3"]), TRUE)
  dem_s <- preparar(readRDS(rutes["s_dem"]), TRUE)
  canvi <- llegir_csv(rutes["canvi"])
  canvi$Codi_Barri <- codi2(canvi$Codi_Barri)
  canvi$Codi_Districte <- codi2(canvi$Codi_Districte)

  stopifnot(nrow(b) == 803L, nrow(b3) == 803L,
            nrow(s) == 1606L, nrow(s3) == 1606L,
            nrow(dem_s) == 1606L, nrow(canvi) == 73L,
            !anyDuplicated(clau(b)), !anyDuplicated(clau(b3)),
            !anyDuplicated(clau(s, TRUE)),
            !anyDuplicated(clau(s3, TRUE)),
            !anyDuplicated(clau(dem_s, TRUE)),
            !anyDuplicated(canvi$Codi_Barri),
            all(table(b$any) == 73L), all(table(s$any) == 146L))
  p_b <- match(clau(b), clau(b3))
  p_s <- match(clau(s, TRUE), clau(s3, TRUE))
  p_dem <- match(clau(s, TRUE), clau(dem_s, TRUE))
  stopifnot(!anyNA(p_b), !anyNA(p_s), !anyNA(p_dem),
            identical(b$Codi_Districte, b3$Codi_Districte[p_b]),
            identical(s$Codi_Districte, s3$Codi_Districte[p_s]),
            igual_numeric(b$poblacio_25_39, b3$poblacio_25_39[p_b]),
            igual_numeric(s$poblacio_25_39, s3$poblacio_25_39[p_s]),
            igual_numeric(s$poblacio_total, dem_s$poblacio_total[p_dem]))

  # D3: traslladar un indicador ja calculat i validat a INT-01.4.
  camps_d3 <- c("poblacio_25_39_nascuda_fora_Espanya_F004",
                "D3_fora_Espanya_25_39_pct")
  stopifnot(all(camps_d3 %in% names(b3)),
            all(camps_d3 %in% names(s3)))
  for (camp in camps_d3) {
    b[[camp]] <- b3[[camp]][p_b]
    s[[camp]] <- s3[[camp]][p_s]
  }
  b$D3_sexes_disponibles <- b3$D3_sexes_disponibles[p_b]
  stopifnot(sum(!is.na(b$D3_fora_Espanya_25_39_pct)) == 683L,
            sum(!is.na(s$D3_fora_Espanya_25_39_pct)) == 1390L,
            all(is.na(b$D3_fora_Espanya_25_39_pct) ==
                  (b$D3_sexes_disponibles != 2L)),
            all(b$D3_fora_Espanya_25_39_pct[
              !is.na(b$D3_fora_Espanya_25_39_pct)] <= 100))

  # F017: serie general, mitjana anual, Barcelona província, base 2025.
  reg <- read.csv(rutes["reg_ipc"], colClasses = "character",
                  fileEncoding = "UTF-8-BOM", check.names = FALSE)
  stopifnot(nrow(reg) == 1L, identical(reg$id_font, "F017"),
            identical(reg$taula_ine, "76154"),
            identical(reg$fitxer, "76154.csv"),
            file.exists(reg$ruta_local),
            identical(tolower(reg$md5),
              tolower(unname(as.character(tools::md5sum(reg$ruta_local))))))
  f <- file(reg$ruta_local, open = "rb")
  bom <- readBin(f, what = "raw", n = 3L)
  close(f)
  codificacio <- if (identical(bom, as.raw(c(239, 187, 191))))
    "UTF-8-BOM" else "latin1"
  ipc_raw <- read.csv2(reg$ruta_local, colClasses = "character",
                       fileEncoding = codificacio, na.strings = character(),
                       check.names = FALSE, stringsAsFactors = FALSE)
  stopifnot(identical(names(ipc_raw), c(
    "Provincias", "Grupos ECOICOP ver.2", "Tipo de dato",
    "Periodo", "Total")))
  normalitzar <- function(x) {
    x <- iconv(enc2utf8(x), to = "ASCII//TRANSLIT", sub = "")
    tolower(gsub("[[:space:]]+", " ", trimws(x)))
  }
  escollida <- trimws(ipc_raw$Provincias) == "08 Barcelona" &
    normalitzar(ipc_raw[["Grupos ECOICOP ver.2"]]) == "indice general" &
    normalitzar(ipc_raw[["Tipo de dato"]]) == "media anual" &
    ipc_raw$Periodo %in% as.character(anys)
  ipc_txt <- ipc_raw[escollida, c("Periodo", "Total")]
  stopifnot(nrow(ipc_txt) == 11L,
            !anyDuplicated(ipc_txt$Periodo),
            setequal(ipc_txt$Periodo, as.character(anys)),
            all(grepl("^[0-9]+(,[0-9]+)?$", trimws(ipc_txt$Total))))
  ipc_txt <- ipc_txt[match(as.character(anys), ipc_txt$Periodo), ]
  ipc <- data.frame(
    any = anys,
    IPC_general_Barcelona_provincia_2025_100 =
      as.numeric(sub(",", ".", ipc_txt$Total, fixed = TRUE)),
    stringsAsFactors = FALSE
  )
  stopifnot(all(is.finite(ipc[[2]]) & ipc[[2]] > 0),
            abs(ipc[[2]][ipc$any == 2025L] - 100) < 1e-8)
  ipc$factor_euros_constants_2025 <-
    ipc$IPC_general_Barcelona_provincia_2025_100[ipc$any == 2025L] /
    ipc$IPC_general_Barcelona_provincia_2025_100
  pos_ipc <- match(b$any, ipc$any)
  stopifnot(!anyNA(pos_ipc))
  b$IPC_general_Barcelona_provincia_2025_100 <- ipc[[2]][pos_ipc]
  b$factor_euros_constants_2025 <- ipc$factor_euros_constants_2025[pos_ipc]

  # D6: euros constants de 2025, no confondre amb els valors nominals.
  preus <- c(lloguer_m2_nominal_F011 = "lloguer_m2_real_2025_F011",
             preu_m2_usat_nominal_F012 = "preu_m2_usat_real_2025_F012")
  stopifnot(all(names(preus) %in% names(b)))
  for (camp in names(preus)) {
    b[[preus[[camp]]]] <- b[[camp]] * b$factor_euros_constants_2025
    stopifnot(identical(is.na(b[[camp]]), is.na(b[[preus[[camp]]]])),
              all(b[[preus[[camp]]]][!is.na(b[[preus[[camp]]]])] > 0),
              igual_numeric(b[[camp]][b$any == 2025L],
                b[[preus[[camp]]]][b$any == 2025L]))
  }
  stopifnot(sum(!is.na(b$lloguer_m2_real_2025_F011)) == 793L,
            sum(!is.na(b$preu_m2_usat_real_2025_F012)) == 783L)

  # Variacions 2015-2025: D3 en punts percentuals; D6 reals en %.
  x15 <- b[b$any == 2015L, , drop = FALSE]
  x25 <- b[b$any == 2025L, , drop = FALSE]
  x15 <- x15[order(x15$Codi_Barri), , drop = FALSE]
  x25 <- x25[match(x15$Codi_Barri, x25$Codi_Barri), , drop = FALSE]
  pos_c <- match(canvi$Codi_Barri, x15$Codi_Barri)
  stopifnot(nrow(x15) == 73L, nrow(x25) == 73L,
            !anyNA(pos_c),
            identical(x15$Codi_Barri, x25$Codi_Barri),
            identical(canvi$Codi_Districte,
                      x15$Codi_Districte[pos_c]))
  x15 <- x15[pos_c, , drop = FALSE]
  x25 <- x25[pos_c, , drop = FALSE]
  camp_d3 <- "D3_fora_Espanya_25_39_pct"
  canvi[[paste0(camp_d3, "_2015")]] <- x15[[camp_d3]]
  canvi[[paste0(camp_d3, "_2025")]] <- x25[[camp_d3]]
  canvi[[paste0(camp_d3, "_delta_pp")]] <- x25[[camp_d3]] - x15[[camp_d3]]
  for (camp in unname(preus)) {
    canvi[[paste0(camp, "_2015")]] <- x15[[camp]]
    canvi[[paste0(camp, "_2025")]] <- x25[[camp]]
    canvi[[paste0(camp, "_delta_eur_m2_2025")]] <-
      x25[[camp]] - x15[[camp]]
    z <- rep(NA_real_, 73L)
    ok <- is.finite(x15[[camp]]) & x15[[camp]] > 0 &
      is.finite(x25[[camp]]) & x25[[camp]] > 0
    z[ok] <- 100 * (x25[[camp]][ok] / x15[[camp]][ok] - 1)
    canvi[[paste0(camp, "_variacio_real_pct")]] <- z
  }

  # D5: mantenir una taula DISTRICTE-any, separada dels barris.
  d5 <- readRDS(rutes["d5"])
  d5s <- readRDS(rutes["d5s"])
  d5$any <- as.integer(as.character(d5$any))
  d5$Codi_Districte <- codi2(d5$Codi_Districte)
  d5s$any <- as.integer(as.character(d5s$any))
  d5s$Codi_Districte <- codi2(d5s$Codi_Districte)
  d5s$SEXE <- as.character(d5s$SEXE)
  stopifnot(nrow(d5) == 110L, nrow(d5s) == 220L,
            !anyDuplicated(clau_d(d5)),
            !anyDuplicated(clau_d(d5s, TRUE)),
            all(table(d5$any) == 10L),
            all(table(d5s$any) == 20L),
            setequal(d5s$SEXE, c("1", "2")))

  # Poblacio de referència: suma dels barris del districte, mateix any i sexe.
  pop_d <- aggregate(b["poblacio_total"],
                     by = b[c("any", "Codi_Districte")], FUN = sum)
  pop_ds <- aggregate(dem_s["poblacio_total"],
                      by = dem_s[c("any", "Codi_Districte", "SEXE")],
                      FUN = sum)
  k_d <- match(clau_d(d5), clau_d(pop_d))
  k_ds <- match(clau_d(d5s, TRUE), clau_d(pop_ds, TRUE))
  stopifnot(nrow(pop_d) == 110L, nrow(pop_ds) == 220L,
            !anyNA(k_d), !anyNA(k_ds),
            !anyDuplicated(clau_d(pop_d)),
            !anyDuplicated(clau_d(pop_ds, TRUE)))
  d5$poblacio_total_districte <- pop_d$poblacio_total[k_d]
  d5s$poblacio_total_districte_sexe <- pop_ds$poblacio_total[k_ds]
  stopifnot(all(d5$poblacio_total_districte > 0),
            all(d5s$poblacio_total_districte_sexe > 0))
  mesures_d5 <- c("entrades_altres_districtes",
                  "sortides_altres_districtes", "canvis_dins_districte",
                  "saldo_interdistrital")
  stopifnot(all(mesures_d5 %in% names(d5)),
            all(mesures_d5 %in% names(d5s)))
  for (camp in mesures_d5) {
    d5[[paste0(camp, "_per_1000_habitants")]] <-
      taxa_mil(d5[[camp]], d5$poblacio_total_districte)
    d5s[[paste0(camp, "_per_1000_habitants")]] <-
      taxa_mil(d5s[[camp]], d5s$poblacio_total_districte_sexe)
  }
  stopifnot(all(tapply(d5$saldo_interdistrital, d5$any, sum) == 0),
            all(tapply(d5s$saldo_interdistrital,
                       list(d5s$any, d5s$SEXE), sum) == 0))
  # El denominador per sexe, agregat, ha de reproduir el total del districte.
  pop_suma <- aggregate(d5s["poblacio_total_districte_sexe"],
                        by = d5s[c("any", "Codi_Districte")], FUN = sum)
  pos_ps <- match(clau_d(d5), clau_d(pop_suma))
  stopifnot(!anyNA(pos_ps),
            igual_numeric(d5$poblacio_total_districte,
                          pop_suma$poblacio_total_districte_sexe[pos_ps]))

  # Variacio del recompte i de la taxa, sense interpretar moviments com a
  # persones uniques ni deduir el desplacament forcat.
  y15 <- d5[d5$any == 2015L, , drop = FALSE]
  y25 <- d5[d5$any == 2025L, , drop = FALSE]
  y15 <- y15[order(y15$Codi_Districte), , drop = FALSE]
  y25 <- y25[match(y15$Codi_Districte, y25$Codi_Districte), , drop = FALSE]
  stopifnot(nrow(y15) == 10L, nrow(y25) == 10L,
            identical(y15$Codi_Districte, y25$Codi_Districte))
  canvi_d5 <- y15[c("Codi_Districte", "Nom_Districte")]
  for (camp in c(mesures_d5,
                 paste0(mesures_d5, "_per_1000_habitants"))) {
    canvi_d5[[paste0(camp, "_2015")]] <- y15[[camp]]
    canvi_d5[[paste0(camp, "_2025")]] <- y25[[camp]]
    canvi_d5[[paste0(camp, "_delta")]] <- y25[[camp]] - y15[[camp]]
  }

  resum <- do.call(rbind, lapply(anys, function(any_ref) {
    z <- b[b$any == any_ref, , drop = FALSE]
    data.frame(
      any = any_ref, barris = nrow(z),
      disponibles_D1 = sum(!is.na(z$D1_25_39_pct)),
      disponibles_D2 = sum(!is.na(z$D2_cat5_16plus_pct)),
      disponibles_D3 = sum(!is.na(z$D3_fora_Espanya_25_39_pct)),
      disponibles_D4_per_1000 =
        sum(!is.na(z$D4_unipersonals_adults_per_1000_habitants)),
      disponibles_D4_pct_domicilis =
        sum(!is.na(z$D4_unipersonals_adults_pct_domicilis)),
      disponibles_D6_lloguer_real =
        sum(!is.na(z$lloguer_m2_real_2025_F011)),
      disponibles_D6_usat_real =
        sum(!is.na(z$preu_m2_usat_real_2025_F012)),
      districtes_D5 = sum(d5$any == any_ref),
      stringsAsFactors = FALSE
    )
  }))
  rownames(resum) <- NULL
  stopifnot(nrow(resum) == 11L,
            all(resum$barris == 73L),
            all(resum$disponibles_D1 == 73L),
            sum(resum$disponibles_D2) == 762L,
            sum(resum$disponibles_D3) == 683L,
            sum(resum$disponibles_D4_pct_domicilis) == 466L,
            sum(resum$disponibles_D6_lloguer_real) == 793L,
            sum(resum$disponibles_D6_usat_real) == 783L,
            all(resum$districtes_D5 == 10L))

  # Escriure fitxers nous, mai modificar les sortides de IND-01.1.
  escriure_csv <- function(z, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      vell <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
      nou <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
      if (!identical(vell, nou)) stop("Fitxer existent diferent: ", ruta)
    } else if (!file.copy(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  sortides <- list(
    "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv" = b,
    "resultats/taules/IND-01_02_indicadors_D1_D2_D3_sexe.csv" = s,
    "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv" = canvi,
    "resultats/taules/IND-01_02_indicadors_D5_districte.csv" = d5,
    "resultats/taules/IND-01_02_indicadors_D5_districte_sexe.csv" = d5s,
    "resultats/taules/IND-01_02_variacions_D5_districtes_2015_2025.csv" = canvi_d5,
    "metadades/IND-01_02_serie_IPC_F017.csv" = ipc,
    "metadades/IND-01_02_resum_cobertura.csv" = resum
  )
  for (ruta in names(sortides)) escriure_csv(sortides[[ruta]], ruta)

  cat("IND-01.2 - AMPLIACIO D3, D5 I DEFLACIO IPC DE D6\n")
  print(resum, row.names = FALSE)
  cat("\nVALIDACIONS GLOBALS\n")
  cat("D3 barri-any: ", sum(!is.na(b$D3_fora_Espanya_25_39_pct)),
      "/803; sexe: ", sum(!is.na(s$D3_fora_Espanya_25_39_pct)),
      "/1606\n", sep = "")
  cat("D5 districte-any: ", nrow(d5), "/110; per sexe: ",
      nrow(d5s), "/220\n", sep = "")
  cat("D6 lloguer real: ", sum(!is.na(b$lloguer_m2_real_2025_F011)),
      "/803; usat real: ",
      sum(!is.na(b$preu_m2_usat_real_2025_F012)), "/803\n", sep = "")
  cat("IPC general Barcelona província, base 2025=100: ",
      ipc[[2]][ipc$any == 2015L], " (2015); ",
      ipc[[2]][ipc$any == 2025L], " (2025)\n", sep = "")
  cat("Canvis D3 2015-2025: ",
      sum(!is.na(canvi[[paste0(camp_d3, "_delta_pp")]])), "/73 barris\n",
      sep = "")
  cat("Canvis reals lloguer: ",
      sum(!is.na(canvi$lloguer_m2_real_2025_F011_variacio_real_pct)),
      "/73; usat: ",
      sum(!is.na(canvi$preu_m2_usat_real_2025_F012_variacio_real_pct)),
      "/73\n", sep = "")
  cat("Resultats: ", length(sortides), " CSV nous (", "6 resultats i 2 metadades).\n", sep = "")
  cat("D5 es manté a escala de districte; saldos interns no equivalen a migració total.\n")
  cat("No s'han modificat originals, registres ni IND-01.1.\n")
})

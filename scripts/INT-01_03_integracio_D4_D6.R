# ============================================================
# INT-01.3 - Integracio de components D4 (domicilis) i D6 (habitatge)
# Ambit: 73 barris, 2015-2025 (803 observacions)
# Entrades: base INT-01.2 i originals F005, F005-ALT, F011 i F012.
# Sense imputacions, percentatges ni ajustos per IPC.
# Originals i registres: nomes lectura; sortides diferents no se sobreescriuen.
# ============================================================

local({
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Cal el paquet 'readxl' a l'entorn del projecte.")
  }
  anys <- 2015:2025
  ruta_base <- "dades/intermedies/INT-01_02_components_D1_D2_barri.rds"
  stopifnot(file.exists(ruta_base))
  base <- readRDS(ruta_base)

  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  clau <- function(d) paste(d$any, d$Codi_Barri, sep = "|")
  stopifnot(nrow(base) == 803L,
            all(c("any", "Codi_Barri", "Codi_Districte",
                  "poblacio_25_39", "numerador_edu_cat5") %in% names(base)),
            !anyDuplicated(clau(base)),
            all(table(base$any) == 73L))
  base$Codi_Barri <- codi2(base$Codi_Barri)
  base$Codi_Districte <- codi2(base$Codi_Districte)
  claus_base <- clau(base)
  stopifnot(setequal(base$any, anys), !anyDuplicated(claus_base))

  csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  registre <- function(font, n, ord, camp = "any") {
    ruta <- file.path("metadades", paste0("registre_procedencia_", font, ".csv"))
    stopifnot(file.exists(ruta))
    r <- csv(ruta)
    stopifnot(all(c("id_font", "ruta_local", "md5", camp) %in% names(r)),
              nrow(r) == n, all(r$id_font == font))
    r <- r[match(ord, r[[camp]]), , drop = FALSE]
    stopifnot(!anyNA(r[[camp]]), identical(r[[camp]], ord),
              all(file.exists(r$ruta_local)),
              identical(unname(as.character(tools::md5sum(r$ruta_local))), r$md5))
    r
  }
  r5 <- registre("F005", 11L, as.character(anys))
  r5a <- registre("F005-ALT", 11L, as.character(anys))
  r11 <- registre("F011", 4L, c("contractes", "lloguer_mensual",
                                  "lloguer_m2", "superficie"), "variable")
  r12 <- registre("F012", 11L, as.character(anys))

  # D4: observacions unipersonals completes i total de domicilis nomes
  # quan TOTES les categories estan publicades a TOTES les seccions.
  llegir_domicilis <- function(r, i, camp, ncat, unipersonals) {
    any_ref <- anys[i]
    d <- csv(r$ruta_local[i])
    necessaris <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
                    "Seccio_Censal", "Valor", camp)
    stopifnot(all(necessaris %in% names(d)),
              identical(unique(d$Data_Referencia), paste0(any_ref, "-01-01")),
              all(d[[camp]] %in% as.character(seq_len(ncat))),
              all(grepl("^[0-9]+$", d$Valor)))
    d$Codi_Districte <- codi2(d$Codi_Districte)
    d$Codi_Barri <- codi2(d$Codi_Barri)
    d$valor <- as.numeric(d$Valor)
    identificadors <- paste(d$Codi_Districte, d$Seccio_Censal,
                            d$Codi_Barri, d[[camp]], sep = "|")
    stopifnot(!anyDuplicated(identificadors),
              all(is.finite(d$valor) & d$valor >= 0))
    sec <- aggregate(
      data.frame(n_categories = rep.int(1L, nrow(d)), total = d$valor),
      by = d[c("Codi_Barri", "Codi_Districte", "Seccio_Censal")], FUN = sum
    )
    stopifnot(nrow(sec) == 1068L, length(unique(sec$Codi_Barri)) == 73L,
              all(sec$n_categories <= ncat))
    z <- d[d[[camp]] %in% unipersonals, , drop = FALSE]
    stopifnot(nrow(z) == 1068L * length(unipersonals))
    unip <- aggregate(z$valor, by = z["Codi_Barri"], FUN = sum)
    names(unip)[2L] <- "unipersonals"
    totals <- aggregate(sec$total, by = sec["Codi_Barri"], FUN = sum)
    names(totals)[2L] <- "total_observat"
    complet <- aggregate(sec$n_categories == ncat,
                         by = sec["Codi_Barri"], FUN = all)
    names(complet)[2L] <- "complet"
    ids <- sprintf("%02d", 1:73)
    pu <- match(ids, unip$Codi_Barri)
    pt <- match(ids, totals$Codi_Barri)
    pc <- match(ids, complet$Codi_Barri)
    stopifnot(!anyNA(pu), !anyNA(pt), !anyNA(pc))
    disponible <- complet$complet[pc]
    total <- ifelse(disponible, totals$total_observat[pt], NA_real_)
    stopifnot(all(unip$unipersonals[pu] >= 0),
              all(unip$unipersonals[pu][disponible] <= total[disponible]))
    data.frame(any = any_ref, Codi_Barri = ids,
               unipersonals = unip$unipersonals[pu],
               total_estricte = total, complet = disponible,
               stringsAsFactors = FALSE)
  }
  cat("INT-01.3 - INTEGRACIO DELS COMPONENTS D4 I D6\n")
  cat("Integrant F005 i F005-ALT...\n")
  f5 <- do.call(rbind, lapply(seq_along(anys), function(i) {
    llegir_domicilis(r5, i, "TIPUS_DOMICILI", 12L, as.character(1:4))
  }))
  f5a <- do.call(rbind, lapply(seq_along(anys), function(i) {
    llegir_domicilis(r5a, i, "N_PERSONES_AGG", 9L, "1")
  }))
  stopifnot(nrow(f5) == 803L, nrow(f5a) == 803L,
            !anyDuplicated(clau(f5)), !anyDuplicated(clau(f5a)),
            setequal(clau(f5), claus_base), setequal(clau(f5a), claus_base))
  i5 <- match(claus_base, clau(f5))
  i5a <- match(claus_base, clau(f5a))
  base$domicilis_unipersonals_18plus_F005 <- f5$unipersonals[i5]
  base$domicilis_unipersonals_totes_edats_F005_ALT <- f5a$unipersonals[i5a]
  a <- f5$total_estricte[i5]
  b <- f5a$total_estricte[i5a]
  solapament <- !is.na(a) & !is.na(b)
  if (!all(a[solapament] == b[solapament])) {
    stop("F005 i F005-ALT: totals complets discordants.")
  }
  base$domicilis_total_candidat_estricte <- ifelse(!is.na(a), a, b)
  base$origen_total_domicilis <- ifelse(!is.na(a), "F005_12_categories",
                                       ifelse(!is.na(b), "F005_ALT_9_categories",
                                              "no_disponible"))
  base$disponible_total_domicilis <- !is.na(base$domicilis_total_candidat_estricte)
  stopifnot(all(base$domicilis_unipersonals_18plus_F005 <=
                  base$domicilis_unipersonals_totes_edats_F005_ALT),
            all(base$domicilis_unipersonals_totes_edats_F005_ALT[
              base$disponible_total_domicilis] <=
              base$domicilis_total_candidat_estricte[
                base$disponible_total_domicilis]))

  # D6 / F011: dades anuals de lloguer i contractes (anys C:M, ordre descendent).
  cat("Integrant F011 (lloguer per m2 i contractes)...\n")
  llegir_f011 <- function(variable, full, fila_any, fila_barri) {
    fila <- r11[r11$variable == variable, , drop = FALSE]
    stopifnot(nrow(fila) == 1L)
    t <- readxl::read_excel(
      fila$ruta_local, sheet = full,
      range = sprintf("A1:M%d", fila_barri + 72L),
      col_names = FALSE, col_types = "text", na = character()
    )
    any_llegit <- suppressWarnings(as.integer(trimws(as.character(
      unlist(t[fila_any, 3:13], use.names = FALSE)
    ))))
    stopifnot(identical(any_llegit, 2025:2015),
              identical(trimws(as.character(t[[1L]][fila_barri + 0:72])),
                        as.character(1:73)))
    do.call(rbind, lapply(seq_along(any_llegit), function(j) {
      data.frame(any = any_llegit[j],
                 Codi_Barri = sprintf("%02d", 1:73),
                 valor_original = trimws(as.character(t[[j + 2L]][fila_barri + 0:72])),
                 stringsAsFactors = FALSE)
    }))
  }
  contractes <- llegir_f011("contractes", "Contractes_BCN", 4L, 20L)
  lloguer <- llegir_f011("lloguer_m2", "Lloguer_m2_BCN", 5L, 21L)
  numero <- function(x) {
    y <- trimws(as.character(x))
    ok <- !is.na(y) & grepl("^[0-9]+([.,][0-9]+)?$", y)
    num <- suppressWarnings(as.numeric(gsub(",", ".", y, fixed = TRUE)))
    list(valid = ok & is.finite(num), valor = num)
  }
  nc <- numero(contractes$valor_original)
  nl <- numero(lloguer$valor_original)
  stopifnot(all(nc$valid), all(nc$valor >= 0),
            all(nl$valid | tolower(lloguer$valor_original) %in% c("nd", "n.d.")),
            all(nl$valor[nl$valid] > 0),
            !anyDuplicated(clau(contractes)), !anyDuplicated(clau(lloguer)))
  ic <- match(claus_base, clau(contractes))
  il <- match(claus_base, clau(lloguer))
  stopifnot(!anyNA(ic), !anyNA(il))
  base$contractes_lloguer_F011 <- nc$valor[ic]
  base$lloguer_m2_nominal_F011 <- ifelse(nl$valid[il], nl$valor[il], NA_real_)
  base$estat_lloguer_m2_F011 <- ifelse(nl$valid[il], "disponible", "no_disponible")

  # D6 / F012: un full anual per any; comprovendes d'usat i preu per m2.
  # Els zeros del PREU no son preus de mercat; els zeros d'operacions si.
  cat("Integrant F012 (compravenda d'usat per m2 i operacions)...\n")
  llegir_f012 <- function(i) {
    any_ref <- anys[i]
    ruta <- r12$ruta_local[i]
    full <- r12$full_anual_candidat[i]
    stopifnot(full %in% readxl::excel_sheets(ruta))
    t <- as.matrix(readxl::read_excel(
      ruta, sheet = full, range = "A1:S160", col_names = FALSE,
      col_types = "text", na = character(), .name_repair = "minimal"
    ))
    stopifnot(ncol(t) == 19L)
    a <- trimws(as.character(t[, 1L]))
    b <- trimws(as.character(t[, 2L]))
    fd <- which(tolower(a) == "districtes municipals" |
                  tolower(b) == "districtes municipals")
    fb <- which(grepl("^barris( municipals)?$", a, ignore.case = TRUE) |
                  grepl("^barris( municipals)?$", b, ignore.case = TRUE))
    stopifnot(length(fd) == 1L, length(fb) == 1L, fb > fd)
    codis <- suppressWarnings(as.integer(a))
    files <- which(seq_len(nrow(t)) > fb & !is.na(codis) & codis %in% 1:73)
    stopifnot(length(files) == 73L, !anyDuplicated(codis[files]),
              setequal(codis[files], 1:73))
    op <- trimws(as.character(t[files, 5L]))
    preu <- trimws(as.character(t[files, 18L]))
    nop <- numero(op)
    np <- numero(preu)
    stopifnot(all(nop$valid), all(nop$valor >= 0),
              all(np$valid | tolower(preu) %in% c("nd", "n.d.")))
    est <- ifelse(np$valid & np$valor == 0, "zero_preu_no_interpretable",
                  ifelse(np$valid & np$valor > 0, "disponible", "no_disponible"))
    data.frame(any = any_ref, Codi_Barri = sprintf("%02d", codis[files]),
               operacions = nop$valor,
               preu_original = preu,
               preu_m2 = ifelse(est == "disponible", np$valor, NA_real_),
               estat_preu = est, stringsAsFactors = FALSE)
  }
  f12 <- do.call(rbind, lapply(seq_along(anys), llegir_f012))
  stopifnot(nrow(f12) == 803L, !anyDuplicated(clau(f12)))
  i12 <- match(claus_base, clau(f12))
  stopifnot(!anyNA(i12))
  base$compravendes_usat_F012 <- f12$operacions[i12]
  base$preu_m2_usat_original_F012 <- f12$preu_original[i12]
  base$preu_m2_usat_nominal_F012 <- f12$preu_m2[i12]
  base$estat_preu_m2_usat_F012 <- f12$estat_preu[i12]

  stopifnot(nrow(base) == 803L, !anyDuplicated(clau(base)),
            sum(base$estat_lloguer_m2_F011 == "disponible") == 793L,
            sum(base$estat_preu_m2_usat_F012 == "disponible") == 783L,
            sum(base$estat_preu_m2_usat_F012 == "zero_preu_no_interpretable") == 18L,
            sum(base$estat_preu_m2_usat_F012 == "no_disponible") == 2L)

  resum <- do.call(rbind, lapply(anys, function(yr) {
    x <- base[base$any == yr, , drop = FALSE]
    data.frame(any = yr, barris = nrow(x),
               unipersonals_adults_D4 = sum(!is.na(x$domicilis_unipersonals_18plus_F005)),
               unipersonals_totes_edats_D4 = sum(!is.na(x$domicilis_unipersonals_totes_edats_F005_ALT)),
               total_domicilis_estricte_disponible = sum(x$disponible_total_domicilis),
               contractes_lloguer = sum(!is.na(x$contractes_lloguer_F011)),
               preu_lloguer_m2_disponible = sum(x$estat_lloguer_m2_F011 == "disponible"),
               compravendes_usat = sum(!is.na(x$compravendes_usat_F012)),
               preu_usat_m2_disponible = sum(x$estat_preu_m2_usat_F012 == "disponible"),
               zeros_preu_usat = sum(x$estat_preu_m2_usat_F012 == "zero_preu_no_interpretable"),
               preus_usat_no_disponibles = sum(x$estat_preu_m2_usat_F012 == "no_disponible"))
  }))
  rownames(resum) <- NULL
  stopifnot(all(resum$barris == 73L),
            all(resum$unipersonals_adults_D4 == 73L),
            all(resum$unipersonals_totes_edats_D4 == 73L),
            sum(resum$total_domicilis_estricte_disponible) == 466L)

  escriure_rds <- function(d, ruta) {
    if (file.exists(ruta)) {
      if (!identical(readRDS(ruta), d)) stop("RDS existent diferent: ", ruta)
    } else saveRDS(d, ruta)
  }
  escriure_csv <- function(d, ruta) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                     readLines(ruta, warn = FALSE, encoding = "UTF-8"))) {
        stop("CSV existent diferent: ", ruta)
      }
    } else if (!file.copy(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  dir.create("dades/intermedies", recursive = TRUE, showWarnings = FALSE)
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  ruta_rds <- "dades/intermedies/INT-01_03_components_D1_D2_D4_D6_barri.rds"
  ruta_csv <- "metadades/INT-01_03_resum_cobertura_D4_D6.csv"
  escriure_rds(base, ruta_rds)
  escriure_csv(resum, ruta_csv)
  print(resum, row.names = FALSE)
  cat("\nD4: numeradors unipersonals complets 803/803; totals estrictes ",
      sum(base$disponible_total_domicilis), "/803.\n", sep = "")
  cat("D6: lloguer m2 793/803; compravenda usat m2 783/803.\n")
  cat("Originals verificats per MD5: 37 (22 CSV, 4 XLSX i 11 Excel).\n")
  cat("Sortida: ", ruta_rds, "\nResum: ", ruta_csv, "\n", sep = "")
  cat("Sense imputacions ni percentatges; originals i registres intactes.\n")
})

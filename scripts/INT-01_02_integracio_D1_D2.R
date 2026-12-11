# ============================================================
# INT-01.2 - Integracio de components D1 (edat) i D2 (educacio)
# Ambit: 73 barris, 2015-2025; detall per sexe i total de barri
# Entrades: base INT-01.1, RDS harmonitzats DAT-03.3a/3b,
#           denominador educatiu consolidat DAT-03.8.
# Sense imputacions ni percentatges. Originals: nomes lectura.
# ============================================================

local({
  entrades <- c(
    base_sexe = "dades/intermedies/INT-01_01_base_barri_any_sexe.rds",
    base_barri = "dades/intermedies/INT-01_01_base_barri_any.rds",
    f001 = "dades/intermedies/F001_harmonitzada_2015_2025.rds",
    denominadors = "dades/intermedies/F001_denominadors_AEB_2015_2025.rds",
    d2 = "metadades/DAT-03_08_detall_denominador_D2.csv"
  )
  if (!all(file.exists(entrades))) {
    stop("Falten entrades: ", paste(names(entrades)[!file.exists(entrades)],
                                   collapse = ", "))
  }
  base_s <- readRDS(entrades["base_sexe"])
  base_b <- readRDS(entrades["base_barri"])
  f001 <- readRDS(entrades["f001"])
  den <- readRDS(entrades["denominadors"])
  d2 <- read.csv(entrades["d2"], colClasses = "character",
                 fileEncoding = "UTF-8-BOM", na.strings = c("NA", ""),
                 check.names = FALSE)

  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  normalitzar <- function(d) {
    stopifnot(all(c("any", "Codi_Barri", "Codi_Districte") %in% names(d)))
    d$any <- as.integer(as.character(d$any))
    d$Codi_Barri <- codi2(d$Codi_Barri)
    d$Codi_Districte <- codi2(d$Codi_Districte)
    if ("SEXE" %in% names(d)) d$SEXE <- as.character(d$SEXE)
    stopifnot(!anyNA(d$any), all(d$any %in% 2015:2025))
    d
  }
  clau <- function(d, per_sexe = TRUE) {
    camps <- c("any", "Codi_Barri", if (per_sexe) "SEXE")
    do.call(paste, c(d[camps], sep = "|"))
  }
  base_s <- normalitzar(base_s)
  base_b <- normalitzar(base_b)
  f001 <- normalitzar(f001)
  den <- normalitzar(den)
  d2 <- normalitzar(d2)

  stopifnot(
    nrow(base_s) == 1606L, nrow(base_b) == 803L,
    !anyDuplicated(clau(base_s)), !anyDuplicated(clau(base_b, FALSE)),
    all(base_s$SEXE %in% c("1", "2")),
    all(table(base_s$any) == 146L), all(table(base_b$any) == 73L),
    nrow(f001) == 107649L,
    all(c("AEB", "SEXE", "EDAT_Q", "valor", "estat_valor") %in% names(f001)),
    !anyDuplicated(f001[c("any", "Codi_Districte", "Codi_Barri",
                           "AEB", "SEXE", "EDAT_Q")]),
    all(f001$estat_valor %in% c("observat", "protegit", "absent")),
    all(is.na(f001$valor) == (f001$estat_valor != "observat")),
    nrow(den) == 7689L,
    all(c("AEB", "SEXE", "poblacio") %in% names(den)),
    !anyDuplicated(den[c("any", "Codi_Districte", "Codi_Barri", "AEB", "SEXE")]),
    all(den$SEXE %in% c("1", "2", "total")),
    all(is.finite(den$poblacio) & den$poblacio >= 0),
    nrow(d2) == 1606L,
    all(c("SEXE", "categoria_5_suma", "denom_candidat",
          "origen_denominador", "disponible") %in% names(d2)),
    !anyDuplicated(clau(d2)), all(d2$disponible %in% c("TRUE", "FALSE"))
  )

  # Les claus de barri no s'han d'unir directament als denominadors AEB:
  # diversos AEB comparteixen el mateix barri, any i sexe. Un match()
  # directe nomes recuperaria el primer AEB, no el total del barri.
  k_base <- clau(base_s)
  den_sexe <- den[den$SEXE %in% c("1", "2"), , drop = FALSE]
  den_barri_s <- aggregate(
    den_sexe$poblacio,
    by = den_sexe[c("any", "Codi_Districte", "Codi_Barri", "SEXE")],
    FUN = sum
  )
  names(den_barri_s)[5L] <- "poblacio"
  k_den_barri <- clau(den_barri_s)
  pos_den <- match(k_base, k_den_barri)
  pos_d2 <- match(k_base, clau(d2))
  stopifnot(nrow(den_barri_s) == 1606L,
            !anyDuplicated(k_den_barri),
            !anyNA(pos_den), !anyNA(pos_d2),
            setequal(k_base, k_den_barri), setequal(k_base, clau(d2)),
            identical(base_s$Codi_Districte,
                      den_barri_s$Codi_Districte[pos_den]),
            identical(base_s$Codi_Districte, d2$Codi_Districte[pos_d2]))

  # D1: comprovacio i agregacio a escala AEB abans d'obtenir el barri.
  # Aquest contrast evita donar per bona una suma territorial si els
  # components no coincideixen amb els denominadors a la mateixa escala.
  edats <- as.integer(as.character(f001$EDAT_Q))
  stopifnot(!anyNA(edats), all(edats %in% 0:21))
  claus_aeb <- c("any", "Codi_Districte", "Codi_Barri", "AEB", "SEXE")
  claus_barri <- c("any", "Codi_Barri", "SEXE")
  clau_aeb <- function(d) do.call(paste, c(d[claus_aeb], sep = "|"))

  k_den_aeb <- clau_aeb(den_sexe)
  stopifnot(nrow(den_sexe) == 5126L, !anyDuplicated(k_den_aeb))
  base_s$poblacio_total <- as.numeric(den_barri_s$poblacio[pos_den])
  stopifnot(all(is.finite(base_s$poblacio_total) &
                  base_s$poblacio_total > 0))

  calcular_grup <- function(codis, etiqueta) {
    x <- f001[edats %in% codis, , drop = FALSE]
    stopifnot(nrow(x) == nrow(den_sexe) * length(codis),
              all(x$SEXE %in% c("1", "2")))
    z <- data.frame(
      registres = rep.int(1L, nrow(x)),
      observats = as.integer(x$estat_valor == "observat"),
      subtotal = ifelse(x$estat_valor == "observat", x$valor, 0)
    )
    g <- aggregate(z, by = x[claus_aeb], FUN = sum)
    k_g <- clau_aeb(g)
    if (nrow(g) != nrow(den_sexe) || anyDuplicated(k_g) ||
        !setequal(k_g, k_den_aeb)) {
      stop("Claus AEB de F001 i denominadors no coincidents: ", etiqueta)
    }
    # Mateix ordre i claus AEB en tots dos costats del contrast.
    g <- g[match(k_den_aeb, k_g), , drop = FALSE]
    stopifnot(identical(clau_aeb(g), k_den_aeb),
              all(g$registres == length(codis)),
              all(g$observats <= g$registres),
              all(is.finite(g$subtotal) & g$subtotal >= 0))

    # Fins i tot un subtotal observat incomplet no ha de superar
    # la poblacio oficial de la mateixa AEB-any-sexe.
    dolents <- which(g$subtotal > den_sexe$poblacio)
    if (length(dolents)) {
      exemples <- data.frame(
        den_sexe[dolents, claus_aeb, drop = FALSE],
        numerador_observat = g$subtotal[dolents],
        denominador_AEB = den_sexe$poblacio[dolents]
      )
      cat("\nINCOHERENCIES AEB - ", etiqueta, "\n", sep = "")
      print(utils::head(exemples, 10L), row.names = FALSE)
      stop("El subtotal d'edat supera la poblacio a escala AEB: ", etiqueta)
    }

    g$complet <- g$observats == g$registres
    barri <- aggregate(
      data.frame(subtotal = g$subtotal,
                 aeb_completes = as.integer(g$complet),
                 n_aeb = rep.int(1L, nrow(g))),
      by = den_sexe[claus_barri], FUN = sum
    )
    stopifnot(nrow(barri) == 1606L,
              !anyDuplicated(clau(barri)),
              setequal(clau(barri), k_base))
    barri <- barri[match(k_base, clau(barri)), , drop = FALSE]
    complet <- barri$aeb_completes == barri$n_aeb
    valor <- ifelse(complet, barri$subtotal, NA_real_)
    stopifnot(all(is.na(valor) == !complet))

    dolents <- which(!is.na(valor) & valor > base_s$poblacio_total)
    if (length(dolents)) {
      exemples <- data.frame(
        base_s[dolents, c("any", "Codi_Barri", "SEXE"), drop = FALSE],
        numerador = valor[dolents],
        denominador = base_s$poblacio_total[dolents]
      )
      cat("\nINCOHERENCIES BARRI - ", etiqueta, "\n", sep = "")
      print(utils::head(exemples, 10L), row.names = FALSE)
      stop("El subtotal d'edat supera el total de barri: ", etiqueta)
    }
    valor
  }
  base_s$poblacio_25_39 <- calcular_grup(5:7, "25-39")
  base_s$poblacio_20_39 <- calcular_grup(4:7, "20-39")
  stopifnot(
    all(is.na(base_s$poblacio_20_39) |
        is.na(base_s$poblacio_25_39) |
        base_s$poblacio_25_39 <= base_s$poblacio_20_39)
  )

  # D2: components consolidats; disponibilitat estricta del denominador.
  n_edu <- suppressWarnings(as.numeric(d2$categoria_5_suma[pos_d2]))
  den_edu <- suppressWarnings(as.numeric(d2$denom_candidat[pos_d2]))
  disponible <- d2$disponible[pos_d2] == "TRUE"
  origen <- d2$origen_denominador[pos_d2]
  stopifnot(all(!is.na(n_edu) & is.finite(n_edu) & n_edu >= 0),
            all(is.na(den_edu) == !disponible),
            all(den_edu[disponible] > 0),
            all(n_edu[disponible] <= den_edu[disponible]),
            all(origen[disponible] %in%
                  c("demografic_directe", "demografic_hibrid",
                    "F002_sis_categories")),
            all(origen[!disponible] == "no_disponible"))
  base_s$numerador_edu_cat5 <- n_edu
  base_s$denominador_edu_16plus <- den_edu
  base_s$origen_denominador_D2 <- origen
  base_s$disponible_D2 <- disponible

  # Total de barri: suma dels dos sexes, pero no es valida D2 si en
  # manca un denominador. D1 es compara amb el total oficial AEB.
  x <- base_s
  x$den_edu_observat <- ifelse(x$disponible_D2,
                               x$denominador_edu_16plus, 0)
  totals <- aggregate(
    x[c("poblacio_total", "poblacio_25_39", "poblacio_20_39",
        "numerador_edu_cat5", "den_edu_observat")],
    by = x[c("any", "Codi_Barri")], FUN = sum
  )
  sexes_valids <- aggregate(as.integer(x$disponible_D2),
                            by = x[c("any", "Codi_Barri")], FUN = sum)
  names(sexes_valids)[3L] <- "sexes_D2_disponibles"
  pos_t <- match(clau(base_b, FALSE), clau(totals, FALSE))
  pos_v <- match(clau(base_b, FALSE), clau(sexes_valids, FALSE))
  stopifnot(!anyNA(pos_t), !anyNA(pos_v),
            all(table(clau(base_s, FALSE)) == 2L))
  base_b$poblacio_total <- totals$poblacio_total[pos_t]
  base_b$poblacio_25_39 <- totals$poblacio_25_39[pos_t]
  base_b$poblacio_20_39 <- totals$poblacio_20_39[pos_t]
  base_b$numerador_edu_cat5 <- totals$numerador_edu_cat5[pos_t]
  base_b$sexes_D2_disponibles <- sexes_valids$sexes_D2_disponibles[pos_v]
  base_b$denominador_edu_16plus <- ifelse(
    base_b$sexes_D2_disponibles == 2L,
    totals$den_edu_observat[pos_t], NA_real_
  )
  base_b$disponible_D2 <- base_b$sexes_D2_disponibles == 2L
  den_total <- den[den$SEXE == "total", , drop = FALSE]
  den_total_b <- aggregate(den_total$poblacio,
                           by = den_total[c("any", "Codi_Barri")], FUN = sum)
  pos_oficial <- match(clau(base_b, FALSE), clau(den_total_b, FALSE))
  stopifnot(!anyNA(pos_oficial),
            all(base_b$poblacio_total == den_total_b$x[pos_oficial]),
            all(base_b$numerador_edu_cat5[base_b$disponible_D2] <=
                  base_b$denominador_edu_16plus[base_b$disponible_D2]),
            sum(base_s$disponible_D2) == 1553L,
            sum(base_b$disponible_D2[base_b$any == 2015L &
                                      base_b$Codi_Barri %in%
                                        base_b$Codi_Barri[base_b$any == 2025L &
                                                            base_b$disponible_D2]]) == 68L)

  resum <- do.call(rbind, lapply(2015:2025, function(a) {
    s <- base_s[base_s$any == a, ]
    b <- base_b[base_b$any == a, ]
    data.frame(any = a, grups_barri_sexe = nrow(s), barris = nrow(b),
               disponibles_D1_25_39 = sum(!is.na(s$poblacio_25_39)),
               disponibles_D1_20_39 = sum(!is.na(s$poblacio_20_39)),
               disponibles_D2_sexe = sum(s$disponible_D2),
               barris_D2_dos_sexes = sum(b$disponible_D2))
  }))
  rownames(resum) <- NULL
  stopifnot(nrow(resum) == 11L,
            all(resum$grups_barri_sexe == 146L),
            all(resum$barris == 73L),
            all(resum$disponibles_D1_25_39 == 146L),
            all(resum$disponibles_D1_20_39 == 146L),
            sum(resum$disponibles_D2_sexe) == 1553L)
  cobertura <- aggregate(as.integer(base_b$disponible_D2),
                         by = base_b["Codi_Barri"], FUN = sum)
  names(cobertura)[2] <- "anys_amb_dos_sexes_D2"
  stopifnot(nrow(cobertura) == 73L,
            sum(cobertura$anys_amb_dos_sexes_D2 == 11L) == 62L)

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
  r_s <- "dades/intermedies/INT-01_02_components_D1_D2_sexe.rds"
  r_b <- "dades/intermedies/INT-01_02_components_D1_D2_barri.rds"
  r_c <- "metadades/INT-01_02_resum_cobertura_D1_D2.csv"
  escriure_rds(base_s, r_s)
  escriure_rds(base_b, r_b)
  escriure_csv(resum, r_c)

  cat("INT-01.2 - INTEGRACIO DELS COMPONENTS D1 I D2\n")
  print(resum, row.names = FALSE)
  cat("\nD2 amb denominador:", sum(base_s$disponible_D2), "de 1606\n")
  cat("Barris D2 complets als dos extrems: 68 de 73\n")
  cat("Barris D2 amb 11 anys complets:",
      sum(cobertura$anys_amb_dos_sexes_D2 == 11L), "de 73\n")
  cat("Sortides:\n", r_s, "\n", r_b, "\n", r_c, "\n", sep = "")
  cat("Sense imputacions ni percentatges; originals i registres intactes.\n")
})

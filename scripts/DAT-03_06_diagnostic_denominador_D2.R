# ============================================================
# DAT-03.6 - Diagnòstic del denominador educatiu (D2)
# Fonts: F002, F001-ALT i F001-DEN-SEX - Open Data BCN
# Període: 2015-2025
# Objectiu: comprovar disponibilitat de població 16+ per barri i sexe.
# Sense imputacions, percentatges ni modificació dels originals.
# ============================================================

local({
  anys <- 2015:2025
  claus <- c("Codi_Districte", "Codi_Barri", "SEXE")

  llegir <- function(ruta) {
    stopifnot(file.exists(ruta))
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  ruta_any <- function(font, any, sufix) {
    file.path("dades/originals", font, paste0(any, "_", sufix, ".csv"))
  }
  valors <- function(d) {
    stopifnot("Valor" %in% names(d), !anyNA(d$Valor))
    es_numeric <- grepl("^[0-9]+$", d$Valor)
    protegits <- d$Valor == ".."
    if (!all(es_numeric | protegits)) {
      stop("Valor inesperat: ", paste(utils::head(unique(
        d$Valor[!(es_numeric | protegits)]), 5L), collapse = ", "))
    }
    x <- numeric(nrow(d))
    x[es_numeric] <- as.numeric(d$Valor[es_numeric])
    data.frame(registres = 1L, protegits = as.integer(protegits),
               suma = x)
  }
  agrupar <- function(d, camps) {
    x <- cbind(d[camps], valors(d))
    aggregate(x[c("registres", "protegits", "suma")],
              by = x[camps], FUN = sum)
  }
  unir_base <- function(base, agregat, camps) {
    z <- merge(base, agregat, by = camps, all.x = TRUE, sort = FALSE)
    for (col in c("registres", "protegits", "suma")) {
      z[[col]][is.na(z[[col]])] <- 0
    }
    z
  }

  diagnosticar_any <- function(any) {
    f2 <- llegir(ruta_any("F002", any, "pad_mdbas_niv-educa-esta_sexe"))
    fa <- llegir(ruta_any("F001-ALT", any, "pad_mdba_sexe_edat-1"))
    den <- llegir(ruta_any("F001-DEN-SEX", any, "pad_mdbas_sexe"))

    camps_f2 <- c(claus, "Seccio_Censal", "NIV_EDUCA_esta", "Valor")
    camps_fa <- c(claus, "AEB", "EDAT_1", "Valor")
    camps_den <- c(claus, "Seccio_Censal", "AEB", "Valor")
    stopifnot(all(camps_f2 %in% names(f2)), all(camps_fa %in% names(fa)),
              all(camps_den %in% names(den)),
              setequal(unique(f2$NIV_EDUCA_esta), as.character(1:6)),
              all(unique(fa$EDAT_1) %in% as.character(0:101)),
              all(as.character(0:100) %in% unique(fa$EDAT_1)),
              setequal(unique(den$SEXE), c("1", "2")))
    for (d in list(f2, fa, den)) {
      stopifnot(identical(unique(d$Data_Referencia),
                          sprintf("%d-01-01", any)))
    }
    stopifnot(!anyDuplicated(f2[c(claus, "Seccio_Censal", "NIV_EDUCA_esta")]),
              !anyDuplicated(fa[c(claus, "AEB", "EDAT_1")]),
              !anyDuplicated(den[c(claus, "Seccio_Censal")]))
    stopifnot(all(grepl("^[0-9]+$", den$Valor)))

    # Base comuna: 73 barris x 2 sexes.
    base <- unique(den[claus])
    stopifnot(nrow(base) == 146L, !anyDuplicated(base[claus]),
              length(unique(base$Codi_Barri)) == 73L,
              all(table(base$Codi_Barri) == 2L))

    # Nombre de seccions i AEB per barri (independentment del sexe).
    unics_sc <- unique(den[c("Codi_Districte", "Codi_Barri", "Seccio_Censal")])
    unics_aeb <- unique(den[c("Codi_Districte", "Codi_Barri", "AEB")])
    nsc <- aggregate(rep.int(1L, nrow(unics_sc)),
                     unics_sc[c("Codi_Districte", "Codi_Barri")], sum)
    naeb <- aggregate(rep.int(1L, nrow(unics_aeb)),
                      unics_aeb[c("Codi_Districte", "Codi_Barri")], sum)
    names(nsc)[3L] <- "n_seccions"
    names(naeb)[3L] <- "n_aeb"
    stopifnot(nrow(unics_sc) == 1068L, nrow(unics_aeb) == 233L)
    b <- merge(merge(base, nsc, by = claus[1:2]), naeb, by = claus[1:2])
    stopifnot(nrow(b) == 146L, !anyNA(b))

    # Opció 1: sumar les sis categories de F002. Exigència estricta:
    # cada secció ha de tenir valor numèric en cadascuna de les sis categories.
    nivells <- merge(b[claus],
                     data.frame(NIV_EDUCA_esta = as.character(1:6)), by = NULL)
    x2 <- unir_base(nivells,
                    agrupar(f2, c(claus, "NIV_EDUCA_esta")),
                    c(claus, "NIV_EDUCA_esta"))
    x2 <- merge(x2, b[c(claus, "n_seccions")], by = claus)
    stopifnot(nrow(x2) == 876L, all(x2$registres <= x2$n_seccions))
    x2$complet <- x2$registres == x2$n_seccions & x2$protegits == 0L
    x2$complet_int <- as.integer(x2$complet)
    x2$absents <- x2$n_seccions - x2$registres
    agg2 <- aggregate(x2[c("complet_int", "absents", "protegits", "suma")],
                      by = x2[claus], FUN = sum)
    stopifnot(nrow(agg2) == 146L, all(agg2$complet_int <= 6L))
    agg2$denom_F002 <- ifelse(agg2$complet_int == 6L,
                             agg2$suma, NA_real_)
    names(agg2)[names(agg2) == "complet_int"] <- "categories_F002_completes"
    names(agg2)[names(agg2) == "absents"] <- "combinacions_F002_absents"
    names(agg2)[names(agg2) == "protegits"] <- "valors_F002_protegits"
    agg2$suma <- NULL
    cinc <- x2[x2$NIV_EDUCA_esta == "5", c(claus, "complet", "suma")]
    names(cinc)[4:5] <- c("categoria_5_completa", "categoria_5_suma")
    sis <- x2[x2$NIV_EDUCA_esta == "6", c(claus, "complet", "suma")]
    names(sis)[4:5] <- c("categoria_6_completa", "categoria_6_suma")
    agg2 <- merge(merge(agg2, cinc, by = claus), sis, by = claus)
    agg2$categoria_5_suma[!agg2$categoria_5_completa] <- NA_real_
    agg2$categoria_6_suma[!agg2$categoria_6_completa] <- NA_real_

    # Opció 2: edats 16-100 de F001-ALT (100 = 100 anys o més).
    # Opció 3: total de F001-DEN-SEX menys edats 0-15 de F001-ALT.
    # En ambdues, cada edat i AEB ha de constar i ser numèric.
    edat <- suppressWarnings(as.integer(fa$EDAT_1))
    stopifnot(!anyNA(edat), all(edat %in% 0:101))
    fa$grup <- ifelse(edat <= 15L, "menors_16",
                      ifelse(edat <= 100L, "majors_16", "edat_desconeguda"))
    ad <- fa[fa$grup != "edat_desconeguda", , drop = FALSE]
    by_edat <- agrupar(ad, c(claus, "grup"))
    graella <- merge(b[claus],
                     data.frame(grup = c("menors_16", "majors_16")), by = NULL)
    ae <- unir_base(graella, by_edat, c(claus, "grup"))
    ae <- merge(ae, b[c(claus, "n_aeb")], by = claus)
    ae$esperats <- ae$n_aeb * ifelse(ae$grup == "menors_16", 16L, 85L)
    stopifnot(nrow(ae) == 292L, all(ae$registres <= ae$esperats))
    ae$complet <- ae$registres == ae$esperats & ae$protegits == 0L
    u <- fa[fa$grup == "edat_desconeguda", claus, drop = FALSE]
    if (nrow(u)) {
      desconeguts <- aggregate(rep.int(1L, nrow(u)), by = u, FUN = sum)
      names(desconeguts)[4L] <- "registres_edat_desconeguda"
    } else {
      desconeguts <- base[FALSE, , drop = FALSE]
      desconeguts$registres_edat_desconeguda <- integer()
    }
    b <- merge(b, desconeguts, by = claus, all.x = TRUE)
    b$registres_edat_desconeguda[is.na(b$registres_edat_desconeguda)] <- 0L
    den_agg <- agrupar(den, claus)
    stopifnot(all(den_agg$protegits == 0), sum(den_agg$registres) == nrow(den))
    names(den_agg)[names(den_agg) == "suma"] <- "poblacio_total"
    den_agg <- den_agg[c(claus, "poblacio_total")]
    b <- merge(b, den_agg, by = claus)

    a_menors <- ae[ae$grup == "menors_16", c(claus, "complet", "suma",
                                                "registres", "protegits", "esperats")]
    names(a_menors)[4:8] <- paste0(c("complet", "suma", "registres",
                                    "protegits", "esperats"), "_menors_16")
    a_majors <- ae[ae$grup == "majors_16", c(claus, "complet", "suma",
                                                "registres", "protegits", "esperats")]
    names(a_majors)[4:8] <- paste0(c("complet", "suma", "registres",
                                    "protegits", "esperats"), "_majors_16")
    b <- merge(merge(b, a_menors, by = claus), a_majors, by = claus)
    b <- merge(b, agg2, by = claus)
    stopifnot(nrow(b) == 146L, !anyDuplicated(b[claus]))
    valid_edat <- b$registres_edat_desconeguda == 0L
    b$denom_F001_ALT_16plus <- ifelse(b$complet_majors_16 & valid_edat,
                                      b$suma_majors_16, NA_real_)
    b$denom_total_menors <- ifelse(b$complet_menors_16 & valid_edat,
                                   b$poblacio_total - b$suma_menors_16,
                                   NA_real_)
    stopifnot(all(b$denom_total_menors[!is.na(b$denom_total_menors)] >= 0))
    b$any <- any
    b$comparacio_F002_i_total_menors <- !is.na(b$denom_F002) &
                                            !is.na(b$denom_total_menors)
    b$diferencia_F002_menors <- ifelse(b$comparacio_F002_i_total_menors,
                                      b$denom_F002 - b$denom_total_menors,
                                      NA_real_)
    b[order(b$Codi_Barri, b$SEXE), ]
  }

  cat("\nDAT-03.6 - DIAGNÒSTIC DEL DENOMINADOR EDUCATIU D2\n")
  detalls <- do.call(rbind, lapply(anys, diagnosticar_any))
  rownames(detalls) <- NULL
  stopifnot(nrow(detalls) == 1606L, all(table(detalls$any) == 146L))

  resum <- do.call(rbind, lapply(anys, function(any) {
    d <- detalls[detalls$any == any, ]
    z <- d$diferencia_F002_menors[!is.na(d$diferencia_F002_menors)]
    data.frame(
      any = any, grups_barri_sexe = nrow(d),
      categoria_5_completa = sum(d$categoria_5_completa),
      denom_F002_disponible = sum(!is.na(d$denom_F002)),
      denom_F001_ALT_16plus_disponible = sum(!is.na(d$denom_F001_ALT_16plus)),
      denom_total_menors_disponible = sum(!is.na(d$denom_total_menors)),
      grups_edat_desconeguda = sum(d$registres_edat_desconeguda > 0L),
      comparables_F002_i_total_menors = length(z),
      comparacions_exactes = sum(z == 0),
      diferencia_absoluta_maxima = if (length(z)) max(abs(z)) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
  cat("\nRESUM ANUAL - DISPONIBILITAT SENSE IMPUTACIONS\n")
  print(resum, row.names = FALSE)
  cat("\nRESUM GLOBAL\n")
  cat("Grups examinats:", nrow(detalls), "\n")
  cat("Categoria educativa 5 completa:", sum(detalls$categoria_5_completa), "\n")
  cat("Denominadors disponibles F002:", sum(!is.na(detalls$denom_F002)), "\n")
  cat("Denominadors disponibles F001-ALT (16+):",
      sum(!is.na(detalls$denom_F001_ALT_16plus)), "\n")
  cat("Denominadors disponibles (total - menors 16):",
      sum(!is.na(detalls$denom_total_menors)), "\n")
  cat("Comparacions exactes F002 vs total-menors:",
      sum(resum$comparacions_exactes), "de",
      sum(resum$comparables_F002_i_total_menors), "\n")

  escriure_csv <- function(d, ruta) {
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      antic <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
      nou <- readLines(tmp, encoding = "UTF-8", warn = FALSE)
      if (!identical(antic, nou)) stop("Fitxer existent diferent: ", ruta)
    } else if (!file.copy(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  r1 <- "metadades/DAT-03_06_resum_denominador_D2.csv"
  r2 <- "metadades/DAT-03_06_detall_denominador_D2.csv"
  escriure_csv(resum, r1)
  escriure_csv(detalls, r2)
  cat("\nDOCUMENTACIÓ\nResum: ", r1,
      "\nDetall: ", r2,
      "\nOriginals, registres i inventari modificats: NO",
      "\nEls resultats NO són encara indicadors educatius.\n", sep = "")
})

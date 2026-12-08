# ============================================================
# DAT-03.7 - Alternativa i cobertura del denominador educatiu D2
# Fonts: F001, F001-ALT, F001-DEN-SEX i diagnòstic DAT-03.6
# Període: 2015-2025
# Objectiu: comprovar un denominador 16+ sense imputar valors.
# ============================================================

local({
  anys <- as.character(2015:2025)
  claus <- c("Codi_Districte", "Codi_Barri", "SEXE")
  ruta_detall <- "metadades/DAT-03_06_detall_denominador_D2.csv"

  llegir <- function(ruta) {
    stopifnot(file.exists(ruta))
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = "NA", check.names = FALSE, stringsAsFactors = FALSE)
  }
  detall <- llegir(ruta_detall)
  camps <- c("any", claus, "n_aeb", "poblacio_total", "denom_F002",
             "denom_total_menors", "categoria_5_completa",
             "registres_edat_desconeguda")
  stopifnot(all(camps %in% names(detall)), nrow(detall) == 1606L,
            setequal(detall$any, anys),
            !anyDuplicated(detall[c("any", claus)]),
            all(table(detall$any) == 146L))
  for (camp in c("n_aeb", "poblacio_total", "denom_F002",
                 "denom_total_menors", "registres_edat_desconeguda")) {
    detall[[camp]] <- suppressWarnings(as.numeric(detall[[camp]]))
  }
  stopifnot(all(!is.na(detall$n_aeb) & detall$n_aeb > 0),
            all(!is.na(detall$poblacio_total) & detall$poblacio_total > 0),
            all(!is.na(detall$registres_edat_desconeguda)),
            all(detall$categoria_5_completa == "TRUE"))

  # Les sumes només són completes si cada AEB té tots els grups
  # exigits, sense cap valor protegit ('..') ni combinació absent.
  agregar_complet <- function(d, base, n_per_aeb) {
    stopifnot(all(c(claus, "Valor") %in% names(d)), nrow(d) > 0L)
    numerics <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
    protegits <- !is.na(d$Valor) & d$Valor == ".."
    if (!all(numerics | protegits)) {
      stop("Valors inesperats: ",
           paste(utils::head(unique(d$Valor[!(numerics | protegits)]), 6L),
                 collapse = ", "))
    }
    x <- d[claus]
    x$registres <- 1L
    x$protegits <- as.integer(protegits)
    x$valor_numeric <- numeric(nrow(d))
    x$valor_numeric[numerics] <- as.numeric(d$Valor[numerics])
    a <- aggregate(x[c("registres", "protegits", "valor_numeric")],
                   by = x[claus], FUN = sum)
    z <- merge(base[claus], a, by = claus, all.x = TRUE, sort = FALSE)
    for (camp in c("registres", "protegits", "valor_numeric")) {
      z[[camp]][is.na(z[[camp]])] <- 0
    }
    pos <- match(do.call(paste, c(z[claus], sep = "|")),
                 do.call(paste, c(base[claus], sep = "|")))
    stopifnot(!anyNA(pos), nrow(z) == 146L)
    esperats <- base$n_aeb[pos] * n_per_aeb
    stopifnot(all(z$registres <= esperats))
    z$complet <- z$registres == esperats & z$protegits == 0L
    z$valor <- ifelse(z$complet, z$valor_numeric, NA_real_)
    z[c(claus, "complet", "valor", "registres", "protegits")]
  }

  revisar_any <- function(any) {
    base <- detall[detall$any == any, , drop = FALSE]
    f1 <- llegir(file.path("dades/originals/F001",
                           paste0(any, "_pad_mdba_sexe_edat-q.csv")))
    alt <- llegir(file.path("dades/originals/F001-ALT",
                            paste0(any, "_pad_mdba_sexe_edat-1.csv")))
    stopifnot(all(c(claus, "AEB", "EDAT_Q", "Valor") %in% names(f1)),
              all(c(claus, "AEB", "EDAT_1", "Valor") %in% names(alt)),
              identical(unique(f1$Data_Referencia), paste0(any, "-01-01")),
              identical(unique(alt$Data_Referencia), paste0(any, "-01-01")),
              !anyDuplicated(f1[c(claus, "AEB", "EDAT_Q")]),
              !anyDuplicated(alt[c(claus, "AEB", "EDAT_1")]))
    # F001: codis quinquennals 0, 1 i 2 = 0-4, 5-9 i 10-14 anys.
    # F001-ALT: EDAT_1 = 15 = edat exacta de 15 anys.
    menors_15 <- f1[f1$EDAT_Q %in% as.character(0:2), , drop = FALSE]
    edat_15 <- alt[alt$EDAT_1 == "15", , drop = FALSE]
    m <- agregar_complet(menors_15, base, 3L)
    e <- agregar_complet(edat_15, base, 1L)
    names(m)[4:7] <- paste0(names(m)[4:7], "_0_14")
    names(e)[4:7] <- paste0(names(e)[4:7], "_15")
    z <- merge(merge(base, m, by = claus), e, by = claus)
    stopifnot(nrow(z) == 146L)

    z$complet_hibrid <- z$complet_0_14 & z$complet_15 &
                        z$registres_edat_desconeguda == 0
    z$denom_hibrid <- ifelse(z$complet_hibrid,
                             z$poblacio_total - z$valor_0_14 - z$valor_15,
                             NA_real_)
    stopifnot(all(z$denom_hibrid[!is.na(z$denom_hibrid)] > 0))

    # Contrastar amb les vies independents, quan ambdues són completes.
    directe <- !is.na(z$denom_hibrid) & !is.na(z$denom_total_menors)
    f002 <- !is.na(z$denom_hibrid) & !is.na(z$denom_F002)
    if (any(z$denom_hibrid[directe] != z$denom_total_menors[directe]) ||
        any(z$denom_hibrid[f002] != z$denom_F002[f002])) {
      stop("Diferències entre denominadors complets (", any,
           "). Revisar F001, F001-ALT i F002 abans de continuar.")
    }
    z$denom_combinat <- ifelse(!is.na(z$denom_total_menors),
                               z$denom_total_menors, z$denom_hibrid)
    z$comparacio_hibrid_directe <- directe
    z$comparacio_hibrid_F002 <- f002
    z[order(z$Codi_Barri, z$SEXE), ]
  }

  dades <- do.call(rbind, lapply(anys, revisar_any))
  rownames(dades) <- NULL
  stopifnot(nrow(dades) == 1606L)
  resum <- do.call(rbind, lapply(anys, function(any) {
    d <- dades[dades$any == any, ]
    bc <- aggregate(as.integer(!is.na(d$denom_combinat)),
                    by = d[c("Codi_Districte", "Codi_Barri")], FUN = sum)
    data.frame(
      any = any, grups_barri_sexe = nrow(d),
      disponibles_directe = sum(!is.na(d$denom_total_menors)),
      disponibles_hibrid = sum(!is.na(d$denom_hibrid)),
      disponibles_combinats = sum(!is.na(d$denom_combinat)),
      barris_amb_dos_sexes = sum(bc$x == 2L),
      comparacions_hibrid_directe = sum(d$comparacio_hibrid_directe),
      comparacions_hibrid_F002 = sum(d$comparacio_hibrid_F002)
    )
  }))
  claus_barri <- c("Codi_Districte", "Codi_Barri")
  ok <- aggregate(as.integer(!is.na(dades$denom_combinat)),
                  by = dades[c("any", claus_barri)], FUN = sum)
  names(ok)[4] <- "sexes_disponibles"
  stopifnot(nrow(ok) == 803L, all(ok$sexes_disponibles %in% 0:2))
  ok$dos_sexes <- ok$sexes_disponibles == 2L
  cobertura <- aggregate(as.integer(ok$dos_sexes),
                         by = ok[claus_barri], FUN = sum)
  names(cobertura)[3] <- "anys_amb_dos_sexes"
  ext <- ok[ok$any %in% c("2015", "2025"), c(claus_barri, "any", "dos_sexes")]
  amples <- reshape(ext, idvar = claus_barri, timevar = "any", direction = "wide")
  names(amples)[names(amples) == "dos_sexes.2015"] <- "dos_sexes_2015"
  names(amples)[names(amples) == "dos_sexes.2025"] <- "dos_sexes_2025"
  cobertura <- merge(cobertura, amples[c(claus_barri, "dos_sexes_2015",
                                         "dos_sexes_2025")], by = claus_barri)
  cobertura$dos_extrems <- cobertura$dos_sexes_2015 & cobertura$dos_sexes_2025
  stopifnot(nrow(cobertura) == 73L, !anyNA(cobertura))

  cat("\nDAT-03.7 - DENOMINADOR HÍBRID I COBERTURA D2\n")
  print(resum, row.names = FALSE)
  cat("\nCOBERTURA 2015-2025\n")
  cat("Grups amb denominador directe:",
      sum(!is.na(dades$denom_total_menors)), "de 1606\n")
  cat("Grups amb denominador híbrid:",
      sum(!is.na(dades$denom_hibrid)), "de 1606\n")
  cat("Grups coberts combinant ambdues vies:",
      sum(!is.na(dades$denom_combinat)), "de 1606\n")
  cat("Comparacions exactes híbrid vs directe:",
      sum(dades$comparacio_hibrid_directe), "\n")
  cat("Comparacions exactes híbrid vs F002:",
      sum(dades$comparacio_hibrid_F002), "\n")
  cat("Barris amb ambdós sexes el 2015 i 2025:",
      sum(cobertura$dos_extrems), "de 73\n")
  cat("Barris amb ambdós sexes en els 11 anys:",
      sum(cobertura$anys_amb_dos_sexes == 11L), "de 73\n")

  # Documentació: nous resultats només, sense reescriure'n altres.
  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      stopifnot(identical(readLines(ruta, warn = FALSE, encoding = "UTF-8"),
                          readLines(temporal, warn = FALSE, encoding = "UTF-8")))
    } else if (!file.copy(temporal, ruta)) stop("No es pot escriure: ", ruta)
  }
  r1 <- "metadades/DAT-03_07_resum_denominador_D2.csv"
  r2 <- "metadades/DAT-03_07_cobertura_barris_D2.csv"
  r3 <- "metadades/DAT-03_07_detall_denominador_D2.csv"
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  escriure_csv(resum, r1)
  escriure_csv(cobertura, r2)
  escriure_csv(dades, r3)
  cat("\nRESULTATS\n", r1, "\n", r2, "\n", r3,
      "\nOriginals, registres i inventari modificats: NO\n", sep = "")
})

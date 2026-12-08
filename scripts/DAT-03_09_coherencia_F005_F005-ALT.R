# ============================================================
# DAT-03.9 - Coherencia dels recomptes de domicilis (D4)
# Fonts: F005 (tipus) i F005-ALT (nombre de persones)
# Periode: 2015-2025
# Objectiu: contrastar els totals publicats per seccio, barri i ciutat.
# Només lectura dels originals; sense imputacions ni indicadors.
# ============================================================

local({
  anys <- 2015:2025
  claus_sec <- c("Codi_Districte", "Seccio_Censal")
  noms_fitxer <- c(
    "F005" = "pad_dom_mdbas_tipus-domicili",
    "F005-ALT" = "pad_dom_mdbas_n-persones"
  )

  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }

  # 1. Comprovar els originals contra els registres de procedencia.
  rutes <- lapply(names(noms_fitxer), function(font) {
    ruta_reg <- paste0("metadades/registre_procedencia_", font, ".csv")
    stopifnot(file.exists(ruta_reg))
    reg <- llegir_csv(ruta_reg)
    pos <- match(as.character(anys), reg$any)
    stopifnot(nrow(reg) == length(anys), !anyNA(pos),
              all(reg$id_font == font))
    reg <- reg[pos, , drop = FALSE]
    esperades <- file.path("dades/originals", font, paste0(
      anys, "_", noms_fitxer[[font]], ".csv"
    ))
    stopifnot(identical(reg$ruta_local, esperades),
              all(file.exists(esperades)),
              identical(unname(as.character(tools::md5sum(esperades))),
                        reg$md5))
    esperades
  })
  names(rutes) <- names(noms_fitxer)

  sumar <- function(d, per, nom) {
    z <- aggregate(as.numeric(d$Valor), by = d[per], FUN = sum)
    names(z)[ncol(z)] <- nom
    z
  }

  contrastar <- function(f, alt, per) {
    z <- merge(sumar(f, per, "total_F005"),
               sumar(alt, per, "total_F005_ALT"),
               by = per, all = TRUE, sort = TRUE)
    stopifnot(!anyNA(z))
    z$diferencia <- z$total_F005 - z$total_F005_ALT
    z
  }

  comparar_any <- function(any_ref) {
    f <- llegir_csv(rutes[["F005"]][match(any_ref, anys)])
    alt <- llegir_csv(rutes[["F005-ALT"]][match(any_ref, anys)])
    camps <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
               "Nom_Barri", "AEB", "Seccio_Censal", "Valor")
    stopifnot(all(c(camps, "TIPUS_DOMICILI") %in% names(f)),
              all(c(camps, "N_PERSONES_AGG") %in% names(alt)),
              identical(unique(f$Data_Referencia),
                        paste0(any_ref, "-01-01")),
              identical(unique(alt$Data_Referencia),
                        paste0(any_ref, "-01-01")),
              all(grepl("^[0-9]+$", f$Valor)),
              all(grepl("^[0-9]+$", alt$Valor)),
              setequal(unique(f$TIPUS_DOMICILI), as.character(1:12)),
              setequal(unique(alt$N_PERSONES_AGG), as.character(1:9)),
              !anyDuplicated(f[c(claus_sec, "TIPUS_DOMICILI")]),
              !anyDuplicated(alt[c(claus_sec, "N_PERSONES_AGG")]))

    # Comprovar correspondencies territorials abans de comparar totals.
    camps_map <- c(claus_sec, "Codi_Barri", "Nom_Barri", "AEB")
    map_f <- unique(f[camps_map])
    map_alt <- unique(alt[camps_map])
    stopifnot(nrow(map_f) == 1068L, nrow(map_alt) == 1068L,
              !anyDuplicated(map_f[claus_sec]),
              !anyDuplicated(map_alt[claus_sec]))
    map <- merge(map_f, map_alt, by = claus_sec,
                 suffixes = c("_F005", "_ALT"), sort = TRUE)
    stopifnot(nrow(map) == 1068L,
              all(map$Codi_Barri_F005 == map$Codi_Barri_ALT),
              all(map$Nom_Barri_F005 == map$Nom_Barri_ALT),
              all(map$AEB_F005 == map$AEB_ALT))

    sec <- contrastar(f, alt, claus_sec)
    barri <- contrastar(f, alt, c("Codi_Districte", "Codi_Barri"))
    districte <- contrastar(f, alt, "Codi_Districte")
    aeb <- contrastar(f, alt, c("Codi_Barri", "AEB"))
    stopifnot(nrow(sec) == 1068L, nrow(barri) == 73L,
              nrow(districte) == 10L, nrow(aeb) == 233L)

    # La categoria 1 d'ALT no restringeix explicitament l'edat;
    # les categories 1-4 de F005 fan referencia a persones 18+.
    unip_f <- f[f$TIPUS_DOMICILI %in% as.character(1:4), ]
    unip_alt <- alt[alt$N_PERSONES_AGG == "1", ]
    unip <- merge(sumar(unip_f, claus_sec, "unip_F005_18plus"),
                  sumar(unip_alt, claus_sec, "unip_ALT_totes_edats"),
                  by = claus_sec, all = TRUE, sort = TRUE)
    stopifnot(nrow(unip) == 1068L, !anyNA(unip))

    # Absencia de registre: no s'equipara a zero.
    abs_c10 <- 1068L - sum(f$TIPUS_DOMICILI == "10")
    abs_alt_6_9 <- sum(vapply(as.character(6:9), function(codi) {
      1068L - sum(alt$N_PERSONES_AGG == codi)
    }, integer(1)))

    resum <- data.frame(
      any = any_ref, seccions = nrow(sec),
      discrepancies_seccio = sum(sec$diferencia != 0),
      discrepancies_aeb = sum(aeb$diferencia != 0),
      discrepancies_barri = sum(barri$diferencia != 0),
      discrepancies_districte = sum(districte$diferencia != 0),
      max_diferencia_absoluta_seccio = max(abs(sec$diferencia)),
      total_publicat_F005 = sum(sec$total_F005),
      total_publicat_F005_ALT = sum(sec$total_F005_ALT),
      diferencia_ciutat = sum(sec$diferencia),
      unipersonals_F005_18plus = sum(unip$unip_F005_18plus),
      unipersonals_ALT_totes_edats = sum(unip$unip_ALT_totes_edats),
      seccions_amb_unipersonals_diferents =
        sum(unip$unip_F005_18plus != unip$unip_ALT_totes_edats),
      absencies_tipus_10_F005 = abs_c10,
      absencies_mides_6_9_ALT = abs_alt_6_9
    )

    sec <- merge(sec, map_f, by = claus_sec, sort = FALSE)
    sec$escala <- "seccio"
    sec$any <- any_ref
    sec <- sec[sec$diferencia != 0,
               c("any", "escala", "Codi_Districte", "Codi_Barri",
                 "Nom_Barri", "AEB", "Seccio_Censal",
                 "total_F005", "total_F005_ALT", "diferencia")]

    # Afegir els casos no coincidents a escala de barri.
    noms <- unique(f[c("Codi_Districte", "Codi_Barri", "Nom_Barri")])
    barri <- merge(barri, noms, by = c("Codi_Districte", "Codi_Barri"))
    barri$any <- any_ref
    barri$escala <- "barri"
    barri$AEB <- NA_character_
    barri$Seccio_Censal <- NA_character_
    barri <- barri[barri$diferencia != 0, names(sec)]
    list(resum = resum, diferencies = rbind(sec, barri))
  }

  resultats <- lapply(anys, comparar_any)
  resum <- do.call(rbind, lapply(resultats, `[[`, "resum"))
  diferencies <- do.call(rbind, lapply(resultats, `[[`, "diferencies"))
  rownames(resum) <- NULL
  rownames(diferencies) <- NULL
  stopifnot(nrow(resum) == 11L,
            all(resum$diferencia_ciutat == 0),
            all(resum$discrepancies_districte == 0),
            all(resum$discrepancies_seccio[resum$any >= 2020] == 0),
            nrow(diferencies) ==
              sum(resum$discrepancies_seccio + resum$discrepancies_barri))

  cat("\nDAT-03.9 - COHERENCIA DE DOMICILIS F005 / F005-ALT\n")
  print(resum[c("any", "discrepancies_seccio", "discrepancies_barri",
                "max_diferencia_absoluta_seccio", "diferencia_ciutat",
                "unipersonals_F005_18plus", "unipersonals_ALT_totes_edats")],
        row.names = FALSE)
  cat("\nDIFERENCIES PER BARRI (si n'hi ha)\n")
  print(diferencies[diferencies$escala == "barri",
                    c("any", "Codi_Barri", "Nom_Barri", "diferencia")],
        row.names = FALSE)

  # 2. Desar nomes resultats de diagnostic, sense reescriure versions diferents.
  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      antic <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
      nou <- readLines(temporal, encoding = "UTF-8", warn = FALSE)
      if (!identical(antic, nou)) stop("Resultat existent diferent: ", ruta)
    } else if (!file.copy(temporal, ruta)) {
      stop("No s'ha pogut escriure: ", ruta)
    }
  }
  dir.create("metadades", showWarnings = FALSE, recursive = TRUE)
  ruta_resum <- "metadades/DAT-03_09_resum_coherencia_domicilis.csv"
  ruta_detall <- "metadades/DAT-03_09_diferencies_coherencia_domicilis.csv"
  escriure_csv(resum, ruta_resum)
  escriure_csv(diferencies, ruta_detall)
  cat("\nRESULTATS\n", ruta_resum, "\n", ruta_detall,
      "\nOriginals, registres i inventari modificats: NO\n",
      "Les absencies de registres no s'han imputat com a zeros.\n", sep = "")
})

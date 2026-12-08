# ============================================================
# DAT-03.8 - Consolidació i cobertura del denominador educatiu D2
# Fonts: diagnòstics DAT-03.6 i DAT-03.7 (F001, F001-ALT,
#        F001-DEN-SEX i F002)
# Període: 2015-2025
# Objectiu: verificar F002 com a alternativa de reserva, sense imputacions.
# Sense indicadors, alteració dels originals ni de l'inventari.
# ============================================================

local({
  anys <- as.character(2015:2025)
  claus <- c("any", "Codi_Districte", "Codi_Barri", "SEXE")
  entrada <- "metadades/DAT-03_07_detall_denominador_D2.csv"
  stopifnot(file.exists(entrada))
  d <- read.csv(entrada, colClasses = "character", fileEncoding = "UTF-8-BOM",
                na.strings = c("NA", ""), check.names = FALSE,
                stringsAsFactors = FALSE)
  camps <- c(claus, "categoria_5_completa", "categoria_5_suma",
             "denom_F002", "denom_total_menors", "denom_hibrid",
             "denom_combinat", "categories_F002_completes",
             "combinacions_F002_absents", "valors_F002_protegits")
  stopifnot(all(camps %in% names(d)), nrow(d) == 1606L,
            !anyNA(d[claus]), !anyDuplicated(d[claus]),
            setequal(d$any, anys), all(table(d$any) == 146L),
            setequal(d$SEXE, c("1", "2")),
            length(unique(d$Codi_Barri)) == 73L,
            all(d$categoria_5_completa == "TRUE"))

  numerics <- c("categoria_5_suma", "denom_F002", "denom_total_menors",
                "denom_hibrid", "denom_combinat", "categories_F002_completes",
                "combinacions_F002_absents", "valors_F002_protegits")
  for (camp in numerics) {
    original <- d[[camp]]
    d[[camp]] <- suppressWarnings(as.numeric(original))
    stopifnot(!any(!is.na(original) & is.na(d[[camp]])))
  }
  stopifnot(all(is.finite(d$categoria_5_suma) & d$categoria_5_suma >= 0),
            all(is.na(d$denom_combinat) | d$denom_combinat > 0),
            all(is.na(d$denom_F002) | d$denom_F002 > 0),
            all(d$categories_F002_completes %in% 0:6),
            all(d$combinacions_F002_absents >= 0),
            all(d$valors_F002_protegits >= 0),
            all(is.na(d$denom_F002) == (d$categories_F002_completes != 6)))

  # Les comparacions independents han de coincidir exactament.
  les_dues <- !is.na(d$denom_combinat) & !is.na(d$denom_F002)
  if (any(d$denom_combinat[les_dues] != d$denom_F002[les_dues])) {
    stop("F002 i el denominador demogràfic no coincideixen en grups comuns.")
  }

  # Ordre de preferència: directe, híbrid, F002 complet; mai imputar.
  d$denom_candidat <- ifelse(!is.na(d$denom_combinat),
                             d$denom_combinat, d$denom_F002)
  d$origen_denominador <- ifelse(!is.na(d$denom_total_menors),
                                 "demografic_directe",
                                 ifelse(!is.na(d$denom_hibrid),
                                        "demografic_hibrid",
                                        ifelse(!is.na(d$denom_F002),
                                               "F002_sis_categories", "no_disponible")))
  d$disponible <- !is.na(d$denom_candidat)
  stopifnot(all(d$denom_candidat[d$disponible] > 0),
            all(d$categoria_5_suma[d$disponible] <=
                  d$denom_candidat[d$disponible]))

  # Cobertura barri-any per separat, sense compensar un sexe amb l'altre.
  barris_any <- aggregate(as.integer(d$disponible),
                          by = d[c("any", "Codi_Districte", "Codi_Barri")],
                          FUN = sum)
  names(barris_any)[4L] <- "sexes_disponibles"
  stopifnot(nrow(barris_any) == 803L,
            all(barris_any$sexes_disponibles %in% 0:2))
  barris_any$dos_sexes <- barris_any$sexes_disponibles == 2L
  cobertura <- aggregate(as.integer(barris_any$dos_sexes),
                         by = barris_any[c("Codi_Districte", "Codi_Barri")],
                         FUN = sum)
  names(cobertura)[3L] <- "anys_amb_dos_sexes"
  cobertura$dos_sexes_2015 <- barris_any$dos_sexes[barris_any$any == "2015"][
    match(cobertura$Codi_Barri,
          barris_any$Codi_Barri[barris_any$any == "2015"])]
  cobertura$dos_sexes_2025 <- barris_any$dos_sexes[barris_any$any == "2025"][
    match(cobertura$Codi_Barri,
          barris_any$Codi_Barri[barris_any$any == "2025"])]
  cobertura$dos_extrems <- cobertura$dos_sexes_2015 & cobertura$dos_sexes_2025
  cobertura <- cobertura[order(cobertura$Codi_Barri), ]
  rownames(cobertura) <- NULL
  stopifnot(nrow(cobertura) == 73L, !anyNA(cobertura),
            all(cobertura$anys_amb_dos_sexes %in% 0:11))

  resum <- do.call(rbind, lapply(anys, function(any) {
    z <- d[d$any == any, ]
    b <- barris_any[barris_any$any == any, ]
    data.frame(
      any = any, grups_barri_sexe = nrow(z),
      directe = sum(!is.na(z$denom_total_menors)),
      hibrid = sum(!is.na(z$denom_hibrid)),
      combinat_demografic = sum(!is.na(z$denom_combinat)),
      F002_complet = sum(!is.na(z$denom_F002)),
      F002_rescatats = sum(is.na(z$denom_combinat) & !is.na(z$denom_F002)),
      disponibles_final = sum(z$disponible),
      no_disponibles = sum(!z$disponible),
      barris_amb_dos_sexes = sum(b$dos_sexes),
      barris_amb_algun_sexe = sum(b$sexes_disponibles >= 1L)
    )
  }))
  rownames(resum) <- NULL

  cat("\nDAT-03.8 - CONSOLIDACIÓ DEL DENOMINADOR D2\n")
  print(resum, row.names = FALSE)
  cat("\nRESUM GLOBAL\n")
  cat("Comparacions exactes F002 vs denominador demogràfic:",
      sum(les_dues), "de", sum(les_dues), "\n")
  cat("Grups rescatats exclusivament amb F002:",
      sum(resum$F002_rescatats), "\n")
  cat("Grups amb denominador candidat:",
      sum(d$disponible), "de", nrow(d), "\n")
  cat("Grups encara sense denominador:", sum(!d$disponible), "\n")
  cat("Barris complets als dos extrems:", sum(cobertura$dos_extrems),
      "de 73\n")
  cat("Barris complets durant els 11 anys:",
      sum(cobertura$anys_amb_dos_sexes == 11L), "de 73\n")
  cat("\nBARRIS SENSE COBERTURA COMPLETA DURANT ELS 11 ANYS\n")
  print(cobertura[cobertura$anys_amb_dos_sexes < 11L,
                  c("Codi_Barri", "anys_amb_dos_sexes",
                    "dos_sexes_2015", "dos_sexes_2025")], row.names = FALSE)

  # Resultats nous i reproduïbles; no reescriure si ja existeixen.
  escriure_csv <- function(dades, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      stopifnot(identical(readLines(ruta, warn = FALSE, encoding = "UTF-8"),
                          readLines(temporal, warn = FALSE, encoding = "UTF-8")))
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  r1 <- "metadades/DAT-03_08_resum_denominador_D2.csv"
  r2 <- "metadades/DAT-03_08_cobertura_barris_D2.csv"
  r3 <- "metadades/DAT-03_08_detall_denominador_D2.csv"
  escriure_csv(resum, r1)
  escriure_csv(cobertura, r2)
  escriure_csv(d[c(claus, "categoria_5_suma", "denom_candidat",
                    "origen_denominador", "disponible",
                    "categories_F002_completes",
                    "combinacions_F002_absents", "valors_F002_protegits")], r3)
  cat("\nRESULTATS\n", r1, "\n", r2, "\n", r3,
      "\nOriginals, registres i inventari modificats: NO\n",
      "Sense imputacions ni percentatges educatius.\n", sep = "")
})

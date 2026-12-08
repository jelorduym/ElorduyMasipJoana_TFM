# ============================================================
# DAT-03.5 - Comparació de les fonts educatives F002 i F002-ALT
# Fonts: Open Data BCN - estoc educatiu; període 2015-2025
# Objectiu: comprovar comparabilitat per barri, sexe i nivell educatiu.
# Sense imputacions, indicadors ni modificació dels originals.
# ============================================================

local({
  anys <- 2015:2025
  claus <- c("Codi_Districte", "Codi_Barri", "SEXE", "NIV_EDUCA_esta")
  grups_edat <- as.character(3:20)

  llegir <- function(any, font) {
    conjunt <- if (font == "F002") {
      "pad_mdbas_niv-educa-esta_sexe"
    } else {
      "pad_mdb_niv-educa-esta_edat-q_sexe"
    }
    ruta <- file.path("dades/originals", font,
                       paste0(any, "_", conjunt, ".csv"))
    stopifnot(file.exists(ruta))
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }

  # El quadre complet esperat és: 73 barris x 2 sexes x 6 nivells.
  base_grups <- function(d) {
    barris <- unique(d[c("Codi_Districte", "Codi_Barri")])
    stopifnot(nrow(barris) == 73L,
              !anyDuplicated(barris$Codi_Barri))
    sexes_nivells <- expand.grid(
      SEXE = c("1", "2"), NIV_EDUCA_esta = as.character(1:6),
      stringsAsFactors = FALSE
    )
    merge(barris, sexes_nivells, by = NULL)
  }

  # Una suma és comparable només quan totes les unitats de partida
  # estan publicades amb un valor numèric (ni '..' ni absències).
  agrupar <- function(d, base, esperats, font) {
    es_numeric <- !is.na(d$Valor) & grepl("^[0-9]+$", d$Valor)
    es_protegit <- !is.na(d$Valor) & d$Valor == ".."
    stopifnot(all(es_numeric | es_protegit))
    valor <- numeric(nrow(d))
    valor[es_numeric] <- as.numeric(d$Valor[es_numeric])
    dades <- d[claus]
    dades$registres <- rep.int(1L, nrow(d))
    dades$protegits <- as.integer(es_protegit)
    dades$suma_numerica <- valor
    agrupat <- aggregate(dades[c("registres", "protegits", "suma_numerica")],
                         by = dades[claus], FUN = sum)
    grup <- merge(base, agrupat, by = claus, all.x = TRUE, sort = FALSE)
    for (col in c("registres", "protegits", "suma_numerica")) {
      grup[[col]][is.na(grup[[col]])] <- 0
    }
    grup <- merge(grup, esperats, by = c("Codi_Districte", "Codi_Barri"),
                  all.x = TRUE, sort = FALSE)
    stopifnot(!anyNA(grup$esperats), nrow(grup) == 876L,
              all(grup$registres <= grup$esperats))
    grup$complet <- grup$registres == grup$esperats & grup$protegits == 0L
    grup$total <- ifelse(grup$complet, grup$suma_numerica, NA_real_)
    grup <- grup[c(claus, "registres", "protegits", "esperats",
                   "complet", "total")]
    mesures <- c("registres", "protegits", "esperats", "complet", "total")
    stopifnot(identical(names(grup), c(claus, mesures)))
    names(grup)[match(mesures, names(grup))] <- paste0(mesures, "_", font)
    grup
  }

  comparar_any <- function(any) {
    f <- llegir(any, "F002")
    a <- llegir(any, "F002-ALT")
    camps_f <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
                 "Seccio_Censal", "NIV_EDUCA_esta", "SEXE", "Valor")
    camps_a <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
                 "EDAT_Q", "NIV_EDUCA_esta", "SEXE", "Valor")
    stopifnot(all(camps_f %in% names(f)), all(camps_a %in% names(a)),
              identical(unique(f$Data_Referencia), sprintf("%d-01-01", any)),
              identical(unique(a$Data_Referencia), sprintf("%d-01-01", any)),
              setequal(unique(f$NIV_EDUCA_esta), as.character(1:6)),
              setequal(unique(a$NIV_EDUCA_esta), as.character(1:6)),
              setequal(unique(a$EDAT_Q), grups_edat),
              !anyDuplicated(f[c("Codi_Districte", "Seccio_Censal",
                                 "NIV_EDUCA_esta", "SEXE")]),
              !anyDuplicated(a[c(claus, "EDAT_Q")]))
    base_f <- base_grups(f)
    base_a <- base_grups(a)
    stopifnot(setequal(base_f$Codi_Barri, base_a$Codi_Barri),
              setequal(do.call(paste, c(base_f[claus], sep = "|")),
                       do.call(paste, c(base_a[claus], sep = "|"))))

    seccions <- unique(f[c("Codi_Districte", "Codi_Barri", "Seccio_Censal")])
    nseccions <- aggregate(rep.int(1L, nrow(seccions)),
                           by = seccions[c("Codi_Districte", "Codi_Barri")],
                           FUN = sum)
    names(nseccions)[3] <- "esperats"
    stopifnot(nrow(seccions) == 1068L, sum(nseccions$esperats) == 1068L)
    nedats <- unique(a[c("Codi_Districte", "Codi_Barri")])
    nedats$esperats <- length(grups_edat)

    t_f <- agrupar(f, base_f, nseccions, "F002")
    t_a <- agrupar(a, base_a, nedats, "F002-ALT")
    d <- merge(t_f, t_a, by = claus, sort = TRUE)
    stopifnot(nrow(d) == 876L)
    d$any <- any
    d$comparables <- d$complet_F002 & d$`complet_F002-ALT`
    d$diferencia <- ifelse(d$comparables,
                          d$`total_F002-ALT` - d$total_F002, NA_real_)

    # Comprovació documentada a DAT-02: categories 3, 4 i 5
    # sempre completes a F002, sense supressions.
    stopifnot(all(d$complet_F002[d$NIV_EDUCA_esta %in% c("3", "4", "5")]))

    resum <- do.call(rbind, lapply(as.character(1:6), function(codi) {
      z <- d[d$NIV_EDUCA_esta == codi, , drop = FALSE]
      dif <- z$diferencia[!is.na(z$diferencia)]
      data.frame(
        any = any, educacio = codi, grups_barri_sexe = nrow(z),
        complets_F002 = sum(z$complet_F002),
        complets_F002_ALT = sum(z$`complet_F002-ALT`),
        comparables = sum(z$comparables),
        coincidencies_exactes = sum(dif == 0),
        diferencies_no_nules = sum(dif != 0),
        diferencia_absoluta_maxima = if (length(dif)) max(abs(dif)) else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
    list(resum = resum, diferencies = d[d$comparables & d$diferencia != 0,
      c("any", claus, "total_F002", "total_F002-ALT", "diferencia"),
      drop = FALSE])
  }

  resultats <- lapply(anys, comparar_any)
  resum <- do.call(rbind, lapply(resultats, `[[`, "resum"))
  diferencies <- do.call(rbind, lapply(resultats, `[[`, "diferencies"))
  rownames(resum) <- NULL
  rownames(diferencies) <- NULL
  stopifnot(nrow(resum) == 66L,
            all(resum$grups_barri_sexe == 146L))

  cat("\nDAT-03.5 - COMPARACIÓ EDUCATIVA F002 / F002-ALT\n")
  columnes_resum <- c("grups_barri_sexe", "complets_F002",
                       "complets_F002_ALT", "comparables",
                       "coincidencies_exactes", "diferencies_no_nules")
  per_nivell <- aggregate(resum[columnes_resum],
                          by = list(educacio = resum$educacio), FUN = sum)
  per_any <- aggregate(resum[columnes_resum],
                       by = list(any = resum$any), FUN = sum)
  cat("\nRESUM PER NIVELL EDUCATIU (2015-2025)\n")
  print(per_nivell, row.names = FALSE)
  cat("\nRESUM PER ANY (TOTES LES CATEGORIES)\n")
  print(per_any, row.names = FALSE)
  cat("\nRESUM GLOBAL\n")
  cat("Grups barri-sexe-nivell examinats:", sum(resum$grups_barri_sexe), "\n")
  cat("Complets F002:", sum(resum$complets_F002), "\n")
  cat("Complets F002-ALT:", sum(resum$complets_F002_ALT), "\n")
  cat("Comparables entre fonts:", sum(resum$comparables), "\n")
  cat("Diferències no nul·les en grups comparables:", nrow(diferencies), "\n")
  if (nrow(diferencies)) {
    cat("\n10 DIFERÈNCIES ABSOLUTES MÉS GRANS\n")
    d <- diferencies[order(-abs(diferencies$diferencia)), , drop = FALSE]
    print(utils::head(d, 10L), row.names = FALSE)
  }

  escriure_csv <- function(d, ruta) {
    temporal <- tempfile(fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    write.csv(d, temporal, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      antic <- readLines(ruta, encoding = "UTF-8", warn = FALSE)
      nou <- readLines(temporal, encoding = "UTF-8", warn = FALSE)
      if (!identical(antic, nou)) stop("Fitxer existent diferent: ", ruta)
    } else if (!file.copy(temporal, ruta)) {
      stop("No es pot desar: ", ruta)
    }
  }
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  ruta_resum <- "metadades/DAT-03_05_comparacio_F002_F002-ALT.csv"
  ruta_dif <- "metadades/DAT-03_05_diferencies_F002_F002-ALT.csv"
  escriure_csv(resum, ruta_resum)
  escriure_csv(diferencies, ruta_dif)
  cat("\nRESULTATS\nResum: ", ruta_resum,
      "\nDiferències: ", ruta_dif,
      "\nOriginals, registres de procedència i inventari modificats: NO\n",
      "Els grups incomplets NO s'han sumat ni tractat com a zeros.\n",
      "Pendent: decidir denominador vàlid de població 16+ abans d'IND-01.\n",
      sep = "")
})

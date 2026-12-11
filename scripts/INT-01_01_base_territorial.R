# ============================================================
# INT-01.1 - Base territorial comuna de barri-any i barri-any-sexe
# Font: F001-DEN-SEX (originals ja verificats a DAT-03.2)
# Període: 2015-2025; 73 barris i 2 sexes
# Objectiu: construir només les claus, sense indicadors ni imputacions.
# Originals i registres de procedència: només lectura.
# ============================================================

local({
  anys <- 2015:2025
  ruta_registre <- "metadades/registre_procedencia_denominadors.csv"
  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  stopifnot(file.exists(ruta_registre))
  registre <- llegir_csv(ruta_registre)
  camps_registre <- c("id_font", "any", "ruta_local", "md5")
  stopifnot(all(camps_registre %in% names(registre)))
  registre <- registre[registre$id_font == "F001-DEN-SEX" &
                         registre$any %in% as.character(anys), , drop = FALSE]
  registre <- registre[match(as.character(anys), registre$any), , drop = FALSE]
  stopifnot(nrow(registre) == 11L,
            identical(registre$any, as.character(anys)),
            !anyDuplicated(registre$any),
            all(file.exists(registre$ruta_local)),
            identical(unname(as.character(tools::md5sum(registre$ruta_local))),
                      registre$md5))

  llegir_any <- function(i) {
    any_ref <- anys[i]
    d <- llegir_csv(registre$ruta_local[i])
    camps <- c("Data_Referencia", "Codi_Districte", "Nom_Districte",
               "Codi_Barri", "Nom_Barri", "SEXE")
    stopifnot(all(camps %in% names(d)), nrow(d) == 2136L,
              identical(unique(d$Data_Referencia),
                        sprintf("%d-01-01", any_ref)),
              all(grepl("^[0-9]{1,2}$", d$Codi_Districte)),
              all(grepl("^[0-9]{1,2}$", d$Codi_Barri)),
              all(d$SEXE %in% c("1", "2")))
    g <- unique(d[c("Codi_Districte", "Nom_Districte",
                    "Codi_Barri", "Nom_Barri", "SEXE")])
    g$Codi_Districte <- sprintf("%02d", as.integer(g$Codi_Districte))
    g$Codi_Barri <- sprintf("%02d", as.integer(g$Codi_Barri))
    stopifnot(nrow(g) == 146L,
              length(unique(g$Codi_Barri)) == 73L,
              length(unique(g$Codi_Districte)) == 10L,
              !anyDuplicated(g[c("Codi_Barri", "SEXE")]),
              all(table(g$Codi_Barri) == 2L))
    g$any <- any_ref
    g[c("any", "Codi_Districte", "Nom_Districte",
        "Codi_Barri", "Nom_Barri", "SEXE")]
  }

  barri_any_sexe <- do.call(rbind, lapply(seq_along(anys), llegir_any))
  barri_any_sexe <- barri_any_sexe[
    order(barri_any_sexe$any, barri_any_sexe$Codi_Barri,
          barri_any_sexe$SEXE), , drop = FALSE]
  rownames(barri_any_sexe) <- NULL
  barri_any <- unique(barri_any_sexe[
    c("any", "Codi_Districte", "Nom_Districte",
      "Codi_Barri", "Nom_Barri")])
  rownames(barri_any) <- NULL

  stopifnot(nrow(barri_any) == 803L,
            nrow(barri_any_sexe) == 1606L,
            !anyDuplicated(barri_any[c("any", "Codi_Barri")]),
            !anyDuplicated(barri_any_sexe[c("any", "Codi_Barri", "SEXE")]),
            all(table(barri_any$any) == 73L),
            all(table(barri_any_sexe$any) == 146L),
            all(table(barri_any_sexe$Codi_Barri) == 22L))

  # No sobreescriure outputs diferents ni reescriure'n versions idèntiques.
  escriure_rds <- function(d, ruta) {
    if (file.exists(ruta)) {
      if (!identical(readRDS(ruta), d)) stop("RDS existent diferent: ", ruta)
    } else {
      saveRDS(d, ruta)
    }
  }
  escriure_csv <- function(d, ruta) {
    if (file.exists(ruta)) {
      anterior <- read.csv(ruta, stringsAsFactors = FALSE,
                           check.names = FALSE, fileEncoding = "UTF-8-BOM")
      if (!identical(anterior, d)) stop("CSV existent diferent: ", ruta)
    } else {
      write.csv(d, ruta, row.names = FALSE, fileEncoding = "UTF-8")
    }
  }

  dir.create("dades/intermedies", recursive = TRUE, showWarnings = FALSE)
  dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
  ruta_any <- "dades/intermedies/INT-01_01_base_barri_any.rds"
  ruta_sexe <- "dades/intermedies/INT-01_01_base_barri_any_sexe.rds"
  ruta_resum <- "metadades/INT-01_01_resum_base_territorial.csv"
  resum <- data.frame(any = anys, barris = rep.int(73L, 11L),
                      grups_barri_sexe = rep.int(146L, 11L),
                      stringsAsFactors = FALSE)
  escriure_rds(barri_any, ruta_any)
  escriure_rds(barri_any_sexe, ruta_sexe)
  escriure_csv(resum, ruta_resum)

  cat("INT-01.1 - BASE TERRITORIAL COMUNA\n")
  cat("Barris-any:", nrow(barri_any), "(73 x 11)\n")
  cat("Barris-any-sexe:", nrow(barri_any_sexe), "(73 x 11 x 2)\n")
  cat("Claus duplicades: 0\n")
  cat("Fitxers originals F001-DEN-SEX i MD5 verificats: 11\n")
  cat("Sortida:", ruta_any, "\n")
  cat("Sortida:", ruta_sexe, "\n")
  cat("Resum:", ruta_resum, "\n")
  cat("Originals, registres i inventari modificats: NO\n")
})

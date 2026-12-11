# ============================================================
# INT-01.5 - Integracio de D5: canvis de domicili entre districtes
# Font: F009, taula de districte de baixa i districte d'alta.
# Ambit: 10 districtes, 2015-2025, dos sexes.
# Distingeix moviments dins del districte, entrades/sortides entre
# districtes i saldo. No son persones uniques ni taxes de migracio.
# Sense imputacions ni assignacions artificials als barris.
# Originals i registres de procedencia: nomes lectura.
# ============================================================

local({
  anys <- 2015:2025
  ruta_reg <- "metadades/registre_procedencia_F009.csv"
  ruta_base <- "dades/intermedies/INT-01_01_base_barri_any.rds"
  stopifnot(file.exists(ruta_reg), file.exists(ruta_base))
  reg <- read.csv(ruta_reg, colClasses = "character",
                  fileEncoding = "UTF-8-BOM", check.names = FALSE)
  camps <- c("id_font", "ruta_local", "md5", "fitxer_csv_intern",
             "md5_csv", "fitxer_metadades_intern", "md5_metadades")
  stopifnot(nrow(reg) == 1L, all(camps %in% names(reg)),
            identical(reg$id_font, "F009"),
            identical(reg$fitxer_csv_intern, "Taula estadistica.csv"),
            identical(reg$fitxer_metadades_intern, "Metadata.txt"),
            file.exists(reg$ruta_local),
            identical(unname(as.character(tools::md5sum(reg$ruta_local))),
                      reg$md5))

  base <- readRDS(ruta_base)
  stopifnot(all(c("any", "Codi_Districte", "Nom_Districte") %in% names(base)),
            nrow(base) == 803L)
  districtes <- unique(base[c("Codi_Districte", "Nom_Districte")])
  stopifnot(nrow(districtes) == 10L,
            !anyDuplicated(districtes$Codi_Districte),
            !anyDuplicated(districtes$Nom_Districte))
  districtes$Codi_Districte <-
    sprintf("%02d", as.integer(as.character(districtes$Codi_Districte)))
  mapa <- setNames(districtes$Codi_Districte, districtes$Nom_Districte)

  # Extreure temporalment i verificar tots dos membres del ZIP.
  carpeta <- tempfile("F009_INT01_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  membres <- utils::unzip(reg$ruta_local, list = TRUE)$Name
  stopifnot(length(membres) == 2L,
            setequal(membres,
                     c(reg$fitxer_csv_intern, reg$fitxer_metadades_intern)))
  utils::unzip(reg$ruta_local, exdir = carpeta)
  ruta_csv <- file.path(carpeta, reg$fitxer_csv_intern)
  ruta_meta <- file.path(carpeta, reg$fitxer_metadades_intern)
  stopifnot(file.exists(ruta_csv), file.exists(ruta_meta),
            identical(unname(as.character(tools::md5sum(ruta_csv))), reg$md5_csv),
            identical(unname(as.character(tools::md5sum(ruta_meta))),
                      reg$md5_metadades))

  # CSV F009: Windows-1252, separador ; i dues capcaleres.
  linies <- iconv(readLines(ruta_csv, warn = FALSE, encoding = "bytes"),
                   from = "CP1252", to = "UTF-8", sub = NA_character_)
  stopifnot(!anyNA(linies))
  camps_csv <- strsplit(linies, ";", fixed = TRUE)
  cap_anys <- camps_csv[[1L]]
  cap_sexes <- camps_csv[[2L]]
  files <- camps_csv[-c(1L, 2L)]
  anys_originals <- as.integer(cap_anys[-c(1L, 2L)])
  stopifnot(length(cap_anys) == 31L,
            identical(anys_originals, 1997:2025),
            length(cap_sexes) == 60L,
            length(files) == 100L,
            all(lengths(files) == 60L),
            identical(cap_anys[1:2], cap_sexes[1:2]))
  for (i in seq_along(anys_originals)) {
    pos <- 2L + 2L * (i - 1L) + (1:2)
    stopifnot(identical(cap_sexes[pos], c("Dona", "Home")))
  }
  ext <- function(j) vapply(files, `[[`, character(1), j)
  nom_districte <- function(x) {
    trimws(sub(" [(]Districte.*$", "", gsub("\u00a0", " ", x, fixed = TRUE)))
  }
  origen_nom <- nom_districte(ext(1L))
  desti_nom <- nom_districte(ext(2L))
  stopifnot(length(unique(origen_nom)) == 10L,
            length(unique(desti_nom)) == 10L,
            setequal(unique(origen_nom), names(mapa)),
            setequal(unique(desti_nom), names(mapa)),
            !anyDuplicated(paste(origen_nom, desti_nom, sep = "|")))
  origen <- unname(mapa[origen_nom])
  desti <- unname(mapa[desti_nom])
  stopifnot(!anyNA(origen), !anyNA(desti))

  # Graella origen-destinacio completa: 100 parelles x 2 sexes x 11 anys.
  fluxos <- do.call(rbind, lapply(anys, function(any_ref) {
    i <- match(any_ref, anys_originals)
    pos <- 2L + 2L * (i - 1L) + (1:2)
    do.call(rbind, lapply(seq_along(pos), function(j) {
      val_txt <- ext(pos[j])
      stopifnot(all(!is.na(val_txt) & grepl("^[0-9]+$", val_txt)))
      data.frame(any = any_ref,
                 Codi_Districte_baixa = origen,
                 Codi_Districte_alta = desti,
                 SEXE = as.character(j),
                 canvis_domicili = as.numeric(val_txt),
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(fluxos) <- NULL
  stopifnot(nrow(fluxos) == 2200L,
            !anyDuplicated(fluxos[c("any", "Codi_Districte_baixa",
                                    "Codi_Districte_alta", "SEXE")]),
            all(is.finite(fluxos$canvis_domicili) &
                  fluxos$canvis_domicili >= 0),
            all(table(fluxos$any) == 200L),
            all(table(fluxos$SEXE) == 1100L))
  fluxos$tipus_moviment <- ifelse(
    fluxos$Codi_Districte_baixa == fluxos$Codi_Districte_alta,
    "mateix_districte", "entre_districtes")
  stopifnot(sum(fluxos$tipus_moviment == "mateix_districte") == 220L)

  # Agregacions de baixa i alta, separant-ne la diagonal.
  sense_diagonal <- fluxos[fluxos$tipus_moviment == "entre_districtes", ]
  diagonal <- fluxos[fluxos$tipus_moviment == "mateix_districte", ]
  agrupar <- function(d, camp) {
    z <- aggregate(d$canvis_domicili,
                   by = d[c("any", camp, "SEXE")], FUN = sum)
    names(z) <- c("any", "Codi_Districte", "SEXE", "n")
    z
  }
  altes <- agrupar(sense_diagonal, "Codi_Districte_alta")
  baixes <- agrupar(sense_diagonal, "Codi_Districte_baixa")
  dins <- agrupar(diagonal, "Codi_Districte_baixa")
  d <- expand.grid(any = anys,
                   Codi_Districte = districtes$Codi_Districte,
                   SEXE = c("1", "2"), stringsAsFactors = FALSE)
  d$any <- as.integer(d$any)
  k <- function(z) paste(z$any, z$Codi_Districte, z$SEXE, sep = "|")
  stopifnot(nrow(d) == 220L, !anyDuplicated(k(d)))
  per_grup <- list(altes = altes, baixes = baixes, dins = dins)
  for (nm in names(per_grup)) {
    z <- per_grup[[nm]]
    pos <- match(k(d), k(z))
    stopifnot(nrow(z) == 220L, !anyNA(pos), !anyDuplicated(k(z)))
    d[[nm]] <- z$n[pos]
  }
  names(d)[names(d) == "altes"] <- "entrades_altres_districtes"
  names(d)[names(d) == "baixes"] <- "sortides_altres_districtes"
  names(d)[names(d) == "dins"] <- "canvis_dins_districte"
  d$saldo_interdistrital <- d$entrades_altres_districtes -
    d$sortides_altres_districtes
  d$moviments_interdistritals <- d$entrades_altres_districtes +
    d$sortides_altres_districtes
  d$Nom_Districte <- unname(setNames(districtes$Nom_Districte,
                                      districtes$Codi_Districte)[d$Codi_Districte])
  d <- d[order(d$any, d$Codi_Districte, d$SEXE), ]
  rownames(d) <- NULL
  stopifnot(!anyNA(d),
            all(d$entrades_altres_districtes >= 0),
            all(d$sortides_altres_districtes >= 0),
            all(d$canvis_dins_districte >= 0),
            all(tapply(d$saldo_interdistrital,
                       list(d$any, d$SEXE), sum) == 0))

  # Districte-any: sumar sexes; mai assignar els fluxos als barris.
  mesures <- c("entrades_altres_districtes", "sortides_altres_districtes",
              "canvis_dins_districte", "saldo_interdistrital",
              "moviments_interdistritals")
  totals <- aggregate(d[mesures], by = d[c("any", "Codi_Districte",
                                           "Nom_Districte")], FUN = sum)
  totals <- totals[order(totals$any, totals$Codi_Districte), ]
  rownames(totals) <- NULL
  stopifnot(nrow(totals) == 110L,
            all(table(totals$any) == 10L),
            all(tapply(totals$saldo_interdistrital, totals$any, sum) == 0))
  resum <- aggregate(totals[c("entrades_altres_districtes",
                                "sortides_altres_districtes",
                                "canvis_dins_districte")],
                     by = totals["any"], FUN = sum)
  names(resum) <- c("any", "entrades_entre_districtes",
                    "sortides_entre_districtes", "canvis_dins_districtes")
  stopifnot(nrow(resum) == 11L,
            identical(resum$entrades_entre_districtes,
                      resum$sortides_entre_districtes))

  escriure <- function(z, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.rds$", ruta)) {
      if (file.exists(ruta)) {
        if (!identical(readRDS(ruta), z)) stop("RDS existent diferent: ", ruta)
      } else saveRDS(z, ruta)
    } else {
      tmp <- tempfile(fileext = ".csv")
      on.exit(unlink(tmp), add = TRUE)
      write.csv(z, tmp, row.names = FALSE, fileEncoding = "UTF-8")
      if (file.exists(ruta)) {
        if (!identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                       readLines(ruta, warn = FALSE, encoding = "UTF-8"))) {
          stop("CSV existent diferent: ", ruta)
        }
      } else if (!file.copy(tmp, ruta)) stop("Error escrivint: ", ruta)
    }
  }
  ruta_od <- "dades/intermedies/INT-01_05_fluxos_D5_origen_desti_sexe.rds"
  ruta_sexe <- "dades/intermedies/INT-01_05_components_D5_districte_any_sexe.rds"
  ruta_districte <- "dades/intermedies/INT-01_05_components_D5_districte_any.rds"
  ruta_resum <- "metadades/INT-01_05_resum_D5.csv"
  escriure(fluxos, ruta_od)
  escriure(d, ruta_sexe)
  escriure(totals, ruta_districte)
  escriure(resum, ruta_resum)

  cat("INT-01.5 - MOBILITAT RESIDENCIAL D5 PER DISTRICTE\n")
  print(resum, row.names = FALSE)
  cat("Fluxos origen-destinacio-sexe:", nrow(fluxos), "(2200 esperats)\n")
  cat("Districtes-any-sexe:", nrow(d), "(220 esperats)\n")
  cat("Districtes-any:", nrow(totals), "(110 esperats)\n")
  cat("Saldo interdistrital de Barcelona: 0 cada any i sexe\n")
  cat("MD5 del ZIP i dels dos membres interns: verificats.\n")
  cat("Resultats:\n", ruta_od, "\n", ruta_sexe, "\n",
      ruta_districte, "\n", ruta_resum, "\n", sep = "")
  cat("D5 no s'ha repartit per barri; originals i registres intactes.\n")
})

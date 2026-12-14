# ============================================================
# ANA-09.1 - Pilot de context socioeconomic: pes de l'atur F013
# Barcelona: 73 barris, 10 districtes i ciutat, 2015-2025.
# Metode: mitjana dels 12 valors mensuals per any i territori.
# F013 NO es la taxa d'atur EPA ni es calcula a partir de F013-ALT.
# Fonts originals i registres de procedencia: nomes lectura.
# Sortida nova; no reescriure'n versions diferents.
# ============================================================

local({
  anys <- 2015:2025
  llegir <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  codi2 <- function(z) sprintf("%02d", as.integer(z))
  escriure_csv_segur <- function(d, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(pattern = "ANA09_", tmpdir = dirname(ruta), fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      md5 <- unname(as.character(tools::md5sum(c(ruta, tmp))))
      if (!identical(md5[1L], md5[2L])) {
        stop("La sortida ja existeix i es diferent: ", ruta,
             ". No es sobreescriu automaticament.")
      }
    } else if (!file.rename(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }

  reg <- llegir("metadades/registre_procedencia_F013.csv")
  stopifnot(nrow(reg) == 1L, reg$id_font[1] == "F013",
            all(c("ruta_local", "md5") %in% names(reg)))
  zip_original <- reg$ruta_local[1]
  stopifnot(file.exists(zip_original),
            identical(unname(as.character(tools::md5sum(zip_original))), reg$md5[1]))
  llegir_zip <- function(membre) {
    con <- unz(zip_original, membre, open = "r")
    on.exit(close(con), add = TRUE)
    linies <- readLines(con, warn = FALSE)
    utf <- iconv(linies, from = "CP1252", to = "UTF-8", sub = NA)
    stopifnot(!anyNA(utf))
    utf
  }
  linies <- llegir_zip("Taula estadistica.csv")
  metadades <- llegir_zip("Metadata.txt")
  stopifnot(any(grepl("Unitat: Taxa", metadades, fixed = TRUE)))
  t <- read.table(text = paste(linies, collapse = "\n"),
                  header = TRUE, sep = ";", quote = "", comment.char = "",
                  check.names = FALSE, colClasses = "character",
                  stringsAsFactors = FALSE)
  stopifnot(nrow(t) == 84L, !anyDuplicated(t$Territori),
            t$Territori[1] == "Barcelona")

  # Codis oficials des de F003 (2015): nomes un diccionari territorial.
  rf3 <- llegir("metadades/registre_procedencia_F003.csv")
  rf3 <- rf3[rf3$id_font == "F003" & rf3$any == "2015", , drop = FALSE]
  stopifnot(nrow(rf3) == 1L, file.exists(rf3$ruta_local),
            identical(unname(as.character(tools::md5sum(rf3$ruta_local))), rf3$md5))
  nomenclator <- llegir(rf3$ruta_local)
  barris <- unique(nomenclator[c("Nom_Barri", "Codi_Barri", "Codi_Districte")])
  districtes <- unique(nomenclator[c("Nom_Districte", "Codi_Districte")])
  stopifnot(nrow(barris) == 73L, nrow(districtes) == 10L,
            !anyDuplicated(barris$Nom_Barri), !anyDuplicated(districtes$Nom_Districte))
  noms_barri <- barris$Nom_Barri
  names(noms_barri) <- barris$Nom_Barri
  noms_barri <- c(noms_barri,
                  "Sant Andreu (Barri)" = "Sant Andreu",
                  "el Poble-sec" = "el Poble Sec - AEI Parc Montjuïc",
                  "la Marina del Prat Vermell" =
                    "la Marina del Prat Vermell - AEI Zona Franca")
  noms_barri <- noms_barri[!names(noms_barri) %in% c(
    "Sant Andreu", "el Poble Sec - AEI Parc Montjuïc",
    "la Marina del Prat Vermell - AEI Zona Franca")]
  noms_districte <- districtes$Nom_Districte
  names(noms_districte) <- districtes$Nom_Districte
  noms_districte <- c(noms_districte,
                      "Sant Andreu (Districte)" = "Sant Andreu",
                      "Sarrià-Sant Gervasi" = "Sarrià-St. Gervasi")
  noms_districte <- noms_districte[!names(noms_districte) %in%
                                         c("Sant Andreu", "Sarrià-St. Gervasi")]
  stopifnot(setequal(t$Territori, c("Barcelona", names(noms_districte),
                                    names(noms_barri))))

  resultat <- vector("list", 84L * length(anys))
  k <- 0L
  for (i in seq_len(nrow(t))) {
    nom <- t$Territori[i]
    if (nom == "Barcelona") {
      escala <- "ciutat"; cod_d <- ""; cod_b <- ""; nom_ref <- nom
    } else if (nom %in% names(noms_districte)) {
      escala <- "districtes"
      nom_ref <- unname(noms_districte[nom]); cod_b <- ""
      cod_d <- codi2(districtes$Codi_Districte[
        match(nom_ref, districtes$Nom_Districte)])
    } else {
      escala <- "barris"
      nom_ref <- unname(noms_barri[nom])
      idx <- match(nom_ref, barris$Nom_Barri)
      stopifnot(!is.na(idx))
      cod_d <- codi2(barris$Codi_Districte[idx])
      cod_b <- codi2(barris$Codi_Barri[idx])
    }
    for (any_ref in anys) {
      cols <- grep(paste0(any_ref, "$"), names(t), value = TRUE)
      stopifnot(length(cols) == 12L)
      x <- suppressWarnings(as.numeric(gsub(",", ".",
                                             unlist(t[i, cols], use.names = FALSE),
                                             fixed = TRUE)))
      stopifnot(length(x) == 12L, all(is.finite(x)),
                all(x >= 0 & x <= 100))
      k <- k + 1L
      resultat[[k]] <- data.frame(
        escala = escala, any = any_ref,
        Codi_Districte = cod_d, Codi_Barri = cod_b,
        Nom_Territori = nom_ref, mesos = 12L,
        pes_atur_mitjana_anual_pct = mean(x),
        pes_atur_desembre_pct = x[12L], stringsAsFactors = FALSE
      )
    }
  }
  d <- do.call(rbind, resultat)
  d <- d[order(d$escala, d$Codi_Districte, d$Codi_Barri,
               d$any), , drop = FALSE]
  rownames(d) <- NULL
  clau <- paste(d$escala, d$Codi_Districte,
                d$Codi_Barri, d$any, sep = "|")
  stopifnot(nrow(d) == 924L, !anyDuplicated(clau),
            sum(d$escala == "barris") == 803L,
            sum(d$escala == "districtes") == 110L,
            sum(d$escala == "ciutat") == 11L)
  ruta_sortida <- "resultats/taules/ANA-09_01_F013_serie_anual.csv"
  escriure_csv_segur(d, ruta_sortida)
  cat("ANA-09.1 | F013: 924 registres anuals, 73 barris, 10 districtes, ciutat.\n")
  cat("Any 2015-2025; 12 mesos/any; sense imputacions.\n")
  cat("Sortida:", ruta_sortida, "\n")
})

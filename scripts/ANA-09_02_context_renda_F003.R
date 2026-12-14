# ============================================================
# ANA-09.2 - Pilot de context socioeconomic: renda F003
# Barcelona: estimacio per 73 barris, 10 districtes i ciutat,
# anys 2015-2023. F003: renda estimada per seccio censal.
# Ponderacio: poblacio padronal de la MATEIXA seccio i any
# (F001-DEN). No es la renda oficial publicada per barri.
# Expressio nominal i real en euros constants de 2025 (F017).
# Fonts originals i registres de procedencia: nomes lectura.
# Sortida nova; no reescriure'n versions diferents.
# ============================================================

local({
  anys <- 2015:2023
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

  r_f003 <- llegir("metadades/registre_procedencia_F003.csv")
  r_den <- llegir("metadades/registre_procedencia_denominadors.csv")
  r_f003 <- r_f003[r_f003$id_font == "F003" &
                       r_f003$any %in% as.character(anys), , drop = FALSE]
  r_den <- r_den[r_den$id_font == "F001-DEN" &
                   r_den$any %in% as.character(anys), , drop = FALSE]
  r_f003 <- r_f003[match(as.character(anys), r_f003$any), , drop = FALSE]
  r_den <- r_den[match(as.character(anys), r_den$any), , drop = FALSE]
  stopifnot(nrow(r_f003) == 9L, nrow(r_den) == 9L,
            identical(r_f003$any, as.character(anys)),
            identical(r_den$any, as.character(anys)),
            all(file.exists(r_f003$ruta_local)),
            all(file.exists(r_den$ruta_local)),
            identical(unname(as.character(tools::md5sum(r_f003$ruta_local))),
                      r_f003$md5),
            identical(unname(as.character(tools::md5sum(r_den$ruta_local))),
                      r_den$md5))
  ipc <- llegir("metadades/IND-01_02_serie_IPC_F017.csv")
  stopifnot(all(c("any", "factor_euros_constants_2025") %in% names(ipc)),
            !anyDuplicated(ipc$any))
  factor <- as.numeric(ipc$factor_euros_constants_2025[
    match(as.character(anys), ipc$any)])
  stopifnot(length(factor) == 9L, all(is.finite(factor) & factor > 0))

  acum <- vector("list", 84L * length(anys))
  k <- 0L
  for (j in seq_along(anys)) {
    a <- anys[j]
    r <- llegir(r_f003$ruta_local[j])
    p <- llegir(r_den$ruta_local[j])
    camps_r <- c("Any", "Codi_Districte", "Nom_Districte",
                 "Codi_Barri", "Nom_Barri", "Seccio_Censal", "Import_Euros")
    camps_p <- c("Codi_Districte", "Codi_Barri", "Seccio_Censal", "Valor")
    stopifnot(all(camps_r %in% names(r)), all(camps_p %in% names(p)),
              nrow(r) == 1068L, nrow(p) == 1068L,
              all(r$Any == as.character(a)))

    # F003 usa la seccio dins del districte (p.ex., 1).
    # F001-DEN usa el codi concatenat (p.ex., 1001).
    # El contrast d'univers i barri es fa ABANS de ponderar.
    seccio_r <- as.integer(r$Seccio_Censal)
    seccio_p <- as.integer(p$Seccio_Censal) %% 1000L
    clau_r <- paste(codi2(r$Codi_Districte),
                    sprintf("%03d", seccio_r), sep = "_")
    clau_p <- paste(codi2(p$Codi_Districte),
                    sprintf("%03d", seccio_p), sep = "_")
    idx <- match(clau_r, clau_p)
    stopifnot(!anyDuplicated(clau_r), !anyDuplicated(clau_p),
              !anyNA(idx), setequal(clau_r, clau_p),
              identical(as.integer(r$Codi_Barri),
                        as.integer(p$Codi_Barri[idx])))
    renda <- suppressWarnings(as.numeric(r$Import_Euros))
    poblacio <- suppressWarnings(as.numeric(p$Valor[idx]))
    stopifnot(all(is.finite(renda) & renda > 0),
              all(is.finite(poblacio) & poblacio >= 0))
    r$renda <- renda
    r$poblacio <- poblacio
    r$cb <- codi2(r$Codi_Barri)
    r$cd <- codi2(r$Codi_Districte)

    # No fer la mitjana simple de seccions: ponderar pel padro.
    afegir <- function(s, escala, cod_d, cod_b, nom) {
      n <- sum(s$poblacio)
      stopifnot(n > 0)
      k <<- k + 1L
      mitjana <- sum(s$renda * s$poblacio) / n
      acum[[k]] <<- data.frame(
        escala = escala, any = a, Codi_Districte = cod_d,
        Codi_Barri = cod_b, Nom_Territori = nom,
        seccions = nrow(s), poblacio_padron = n,
        renda_per_capita_ponderada_nominal_eur = mitjana,
        renda_per_capita_ponderada_real_2025_eur = mitjana * factor[j],
        stringsAsFactors = FALSE
      )
    }
    per_barri <- split(r, r$cb)
    per_districte <- split(r, r$cd)
    stopifnot(length(per_barri) == 73L, length(per_districte) == 10L)
    for (s in per_barri) {
      stopifnot(length(unique(s$cb)) == 1L,
                length(unique(s$cd)) == 1L,
                length(unique(s$Nom_Barri)) == 1L)
      afegir(s, "barris", s$cd[1], s$cb[1], s$Nom_Barri[1])
    }
    for (s in per_districte) {
      stopifnot(length(unique(s$cd)) == 1L,
                length(unique(s$Nom_Districte)) == 1L)
      afegir(s, "districtes", s$cd[1], "", s$Nom_Districte[1])
    }
    afegir(r, "ciutat", "", "", "Barcelona")
  }
  d <- do.call(rbind, acum)
  d <- d[order(d$escala, d$Codi_Districte, d$Codi_Barri,
               d$any), , drop = FALSE]
  rownames(d) <- NULL
  clau <- paste(d$escala, d$Codi_Districte,
                d$Codi_Barri, d$any, sep = "|")
  stopifnot(nrow(d) == 756L, !anyDuplicated(clau),
            sum(d$escala == "barris") == 657L,
            sum(d$escala == "districtes") == 90L,
            sum(d$escala == "ciutat") == 9L)
  ruta_sortida <- "resultats/taules/ANA-09_02_F003_renda_ponderada_anual.csv"
  escriure_csv_segur(d, ruta_sortida)
  cat("ANA-09.2 | F003: 756 registres anuals, 2015-2023.\n")
  cat("F003 i F001-DEN: 1068 seccions i claus exactes en cada any.\n")
  cat("Estimacions derivades; NO xifres oficials agregades per barri.\n")
  cat("Sortida:", ruta_sortida, "\n")
})

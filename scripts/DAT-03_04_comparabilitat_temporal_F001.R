# DAT-03.4b - Comparabilitat temporal dels agregats F001 (2015 i 2025)
# Diagnostica la disponibilitat als dos extrems del periode, per grup d'edat,
# sexe i nivell territorial. No imputa dades ni modifica fitxers.

local({
  ruta <- "dades/intermedies/F001_harmonitzada_2015_2025.rds"
  if (!file.exists(ruta)) stop("No es troba el fitxer: ", ruta)
  f001 <- readRDS(ruta)

  territori <- c("Codi_Districte", "Codi_Barri", "AEB")
  claus <- c("any", territori, "SEXE", "EDAT_Q")
  estats <- c("observat", "protegit", "absent")
  edats <- suppressWarnings(as.integer(f001$EDAT_Q))

  stopifnot(
    all(c(claus, "valor", "estat_valor") %in% names(f001)),
    nrow(f001) == 107649L,
    !anyNA(f001[c(claus, "estat_valor")]),
    !anyDuplicated(f001[claus]),
    setequal(f001$any, 2015:2025),
    setequal(f001$SEXE, c("1", "2")),
    all(!is.na(edats) & edats %in% 0:21),
    all(f001$estat_valor %in% estats),
    all(is.na(f001$valor) == (f001$estat_valor != "observat")),
    sum(edats == 21L) == 3L
  )

  # Només els anys extrems. 'No consta' no forma part dels grups d'edat.
  seleccionar <- f001$any %in% c(2015L, 2025L) & edats <= 20L
  d <- f001[seleccionar, , drop = FALSE]
  edat <- edats[seleccionar]
  grups <- c("0-14", "15-29", "30-44", "45-64", "65-89", "90+")
  d$grup_edat <- as.character(cut(
    edat * 5L,
    breaks = c(-1, 14, 29, 44, 64, 89, Inf),
    labels = grups
  ))
  stopifnot(!anyNA(d$grup_edat), nrow(d) == 2L * 233L * 2L * 21L)

  comparar <- function(nivell, sexe) {
    unitats <- switch(nivell, AEB = 233L, Barri = 73L, Districte = 10L)
    codis <- switch(nivell,
                    AEB = territori,
                    Barri = c("Codi_Districte", "Codi_Barri"),
                    Districte = "Codi_Districte"
    )
    x <- if (sexe == "total") d else d[d$SEXE == sexe, , drop = FALSE]

    # Un agregat és complet només si totes les cel·les són observades.
    disponibilitat <- aggregate(
      as.integer(x$estat_valor == "observat"),
      by = x[c("any", codis, "grup_edat")],
      FUN = min
    )
    names(disponibilitat)[ncol(disponibilitat)] <- "complet"
    stopifnot(nrow(disponibilitat) == 2L * unitats * length(grups))

    clau_unitat <- c(codis, "grup_edat")
    a <- disponibilitat[disponibilitat$any == 2015L,
                        c(clau_unitat, "complet"), drop = FALSE]
    b <- disponibilitat[disponibilitat$any == 2025L,
                        c(clau_unitat, "complet"), drop = FALSE]
    names(a)[ncol(a)] <- "complet_2015"
    names(b)[ncol(b)] <- "complet_2025"

    # L'aparellament exigeix els mateixos codis territorials als dos anys.
    parelles <- merge(a, b, by = clau_unitat, all = TRUE)
    stopifnot(
      nrow(a) == unitats * length(grups),
      nrow(b) == unitats * length(grups),
      nrow(parelles) == unitats * length(grups),
      !anyNA(parelles),
      all(parelles$complet_2015 %in% 0:1),
      all(parelles$complet_2025 %in% 0:1)
    )

    resultat <- aggregate(
      data.frame(
        unitats = rep.int(1L, nrow(parelles)),
        completes_2015 = parelles$complet_2015,
        completes_2025 = parelles$complet_2025,
        parelles_valides = as.integer(
          parelles$complet_2015 == 1L & parelles$complet_2025 == 1L
        )
      ),
      by = parelles["grup_edat"], FUN = sum
    )
    resultat$nivell <- nivell
    resultat$SEXE <- sexe
    resultat <- resultat[c(
      "nivell", "SEXE", "grup_edat", "unitats", "completes_2015",
      "completes_2025", "parelles_valides"
    )]
    stopifnot(
      nrow(resultat) == length(grups),
      all(resultat$unitats == unitats),
      all(resultat$parelles_valides <= pmin(
        resultat$completes_2015, resultat$completes_2025
      ))
    )
    resultat
  }

  combinacions <- expand.grid(
    nivell = c("AEB", "Barri", "Districte"),
    SEXE = c("1", "2", "total"),
    stringsAsFactors = FALSE
  )
  resum <- do.call(rbind, lapply(seq_len(nrow(combinacions)), function(i) {
    comparar(combinacions$nivell[i], combinacions$SEXE[i])
  }))
  resum$percent_parelles_valides <- round(
    100 * resum$parelles_valides / resum$unitats, 1
  )
  resum <- resum[order(
    match(resum$nivell, c("AEB", "Barri", "Districte")),
    match(resum$grup_edat, grups),
    match(resum$SEXE, c("1", "2", "total"))
  ), , drop = FALSE]
  rownames(resum) <- NULL

  stopifnot(
    nrow(resum) == 54L,
    sum(resum$unitats) == (233L + 73L + 10L) * 6L * 3L,
    all(resum$parelles_valides <= resum$completes_2015),
    all(resum$parelles_valides <= resum$completes_2025)
  )

  cat("\nVALIDACIO DAT-03.4b - COMPARABILITAT TEMPORAL 2015-2025\n")
  print(resum, row.names = FALSE)
  cat("\nTotal de parelles territori-grup-sexe:", sum(resum$unitats), "\n")
  cat("Grups provisionals:", paste(grups, collapse = ", "), "\n")
  cat("Parelles valides: mateix identificador i dades completes als dos anys.\n")
  cat("Les geometries territorials es revisaran a DAT-04.\n")
  cat("No s'han imputat valors ni modificat fitxers.\n")
  cat("Validacio completada correctament.\n")
})

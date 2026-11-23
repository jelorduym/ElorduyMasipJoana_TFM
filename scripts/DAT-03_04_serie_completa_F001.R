# DAT-03.4c - Disponibilitat de series anuals completes de F001 (2015-2025)
# Una serie es completa si totes les celles del grup son observades
# en cadascun dels onze anys. No imputa ni escriu fitxers.

local({
  ruta <- "dades/intermedies/F001_harmonitzada_2015_2025.rds"
  if (!file.exists(ruta)) stop("No es troba el fitxer: ", ruta)
  f001 <- readRDS(ruta)
  edat <- suppressWarnings(as.integer(f001$EDAT_Q))
  claus <- c("any", "Codi_Districte", "Codi_Barri", "AEB", "SEXE", "EDAT_Q")

  stopifnot(
    all(c(claus, "valor", "estat_valor") %in% names(f001)),
    nrow(f001) == 107649L,
    !anyNA(f001[c(claus, "estat_valor")]),
    !anyDuplicated(f001[claus]),
    setequal(f001$any, 2015:2025),
    setequal(f001$SEXE, c("1", "2")),
    all(!is.na(edat) & edat %in% 0:21),
    all(f001$estat_valor %in% c("observat", "protegit", "absent")),
    all(is.na(f001$valor) == (f001$estat_valor != "observat")),
    sum(edat == 21L) == 3L
  )

  # Grups exploratoris identics als de DAT-03.4a i DAT-03.4b.
  d <- f001[edat <= 20L, , drop = FALSE]
  grups <- c("0-14", "15-29", "30-44", "45-64", "65-89", "90+")
  d$grup_edat <- as.character(cut(
    edat[edat <= 20L] * 5L,
    breaks = c(-1, 14, 29, 44, 64, 89, Inf),
    labels = grups
  ))
  stopifnot(nrow(d) == 107646L, !anyNA(d$grup_edat))

  nivells <- list(
    AEB = c("Codi_Districte", "Codi_Barri", "AEB"),
    Barri = c("Codi_Districte", "Codi_Barri"),
    Districte = "Codi_Districte"
  )
  n_unitats <- c(AEB = 233L, Barri = 73L, Districte = 10L)

  analitzar <- function(nivell, sexe) {
    codis <- nivells[[nivell]]
    x <- if (sexe == "total") d else d[d$SEXE == sexe, , drop = FALSE]

    # Agregat anual: complet nomes si totes les seves celles son observades.
    anual <- aggregate(
      as.integer(x$estat_valor == "observat"),
      by = x[c("any", codis, "grup_edat")], FUN = min
    )
    names(anual)[ncol(anual)] <- "complet"
    stopifnot(nrow(anual) == 11L * n_unitats[[nivell]] * length(grups))

    # Nombre d'anys amb agregat complet per a cada unitat i grup.
    serie <- aggregate(
      anual$complet, by = anual[c(codis, "grup_edat")], FUN = sum
    )
    names(serie)[ncol(serie)] <- "anys_complets"
    stopifnot(
      nrow(serie) == n_unitats[[nivell]] * length(grups),
      all(serie$anys_complets %in% 0:11)
    )

    resultat <- aggregate(
      data.frame(
        unitats = rep.int(1L, nrow(serie)),
        series_completes = as.integer(serie$anys_complets == 11L),
        amb_10_o_11_anys = as.integer(serie$anys_complets >= 10L)
      ),
      by = serie["grup_edat"], FUN = sum
    )
    resultat$nivell <- nivell
    resultat$SEXE <- sexe
    resultat[c("nivell", "SEXE", "grup_edat", "unitats",
               "series_completes", "amb_10_o_11_anys")]
  }

  combinacions <- expand.grid(
    nivell = names(nivells), SEXE = c("1", "2", "total"),
    stringsAsFactors = FALSE
  )
  resum <- do.call(rbind, lapply(seq_len(nrow(combinacions)), function(i) {
    analitzar(combinacions$nivell[i], combinacions$SEXE[i])
  }))
  resum$percent_series_completes <- round(
    100 * resum$series_completes / resum$unitats, 1
  )
  resum <- resum[order(
    match(resum$nivell, names(nivells)),
    match(resum$grup_edat, grups),
    match(resum$SEXE, c("1", "2", "total"))
  ), , drop = FALSE]
  rownames(resum) <- NULL

  stopifnot(
    nrow(resum) == 54L,
    sum(resum$unitats) == 5688L,
    all(resum$series_completes <= resum$amb_10_o_11_anys),
    all(resum$amb_10_o_11_anys <= resum$unitats)
  )

  cat("\nVALIDACIO DAT-03.4c - SERIES COMPLETES 2015-2025\n")
  print(resum, row.names = FALSE)
  cat("\nSeries completes: 11 anualitats, sense cap valor protegit o absent.\n")
  cat("La columna 'amb_10_o_11_anys' es nomes diagnostica, no valida series incompletes.\n")
  cat("Les geometries territorials es revisaran a DAT-04.\n")
  cat("No s'han imputat valors ni modificat fitxers.\n")
  cat("Validacio completada correctament.\n")
})

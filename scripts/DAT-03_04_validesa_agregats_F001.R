# DAT-03.4a - Validesa i cobertura dels agregats demografics F001
# Diagnostic exploratori per edat, sexe i nivell territorial (2015-2025).
# No imputa absencies, no reconstrueix valors protegits i no desa fitxers.

local({
  ruta_f001 <- "dades/intermedies/F001_harmonitzada_2015_2025.rds"
  ruta_den <- "dades/intermedies/F001_denominadors_AEB_2015_2025.rds"
  if (!all(file.exists(c(ruta_f001, ruta_den)))) {
    stop("Cal disposar dels dos fitxers RDS validats a DAT-03.3.")
  }

  f001 <- readRDS(ruta_f001)
  den <- readRDS(ruta_den)
  territori <- c("Codi_Districte", "Codi_Barri", "AEB")
  claus <- c("any", territori, "SEXE")
  edat <- suppressWarnings(as.integer(f001$EDAT_Q))

  stopifnot(
    all(c(claus, "EDAT_Q", "valor", "estat_valor") %in% names(f001)),
    all(c(claus, "poblacio") %in% names(den)),
    nrow(f001) == 107649L,
    nrow(den) == 7689L,
    !anyNA(f001[c(claus, "EDAT_Q", "estat_valor")]),
    !anyDuplicated(f001[c(claus, "EDAT_Q")]),
    setequal(f001$any, 2015:2025),
    setequal(f001$SEXE, c("1", "2")),
    all(!is.na(edat) & edat %in% 0:21),
    all(f001$estat_valor %in% c("observat", "protegit", "absent")),
    all(is.na(f001$valor) == (f001$estat_valor != "observat")),
    sum(edat == 21L) == 3L
  )

  # Les mateixes AEB-any han d'estar disponibles als denominadors.
  id_aeb <- c("any", territori)
  aeb_f001 <- unique(f001[id_aeb])
  aeb_den <- den[den$SEXE == "total", id_aeb, drop = FALSE]
  stopifnot(
    nrow(aeb_f001) == 2563L,
    nrow(aeb_den) == 2563L,
    nrow(merge(aeb_f001, aeb_den, by = id_aeb)) == 2563L
  )

  # Grups provisionals, nomes per diagnosticar disponibilitat.
  # EDAT_Q 21 ('No consta') queda fora dels grups d'edat.
  d <- f001[edat <= 20L, , drop = FALSE]
  grups <- c("0-14", "15-29", "30-44", "45-64", "65-89", "90+")
  d$grup_edat <- as.character(cut(
    edat[edat <= 20L] * 5L,
    breaks = c(-1, 14, 29, 44, 64, 89, Inf),
    labels = grups
  ))
  stopifnot(!anyNA(d$grup_edat), nrow(d) == 107646L)

  analitzar <- function(nivell, sexe) {
    keys <- switch(nivell,
                   AEB = c("any", territori),
                   Barri = c("any", "Codi_Districte", "Codi_Barri"),
                   Districte = c("any", "Codi_Districte")
    )
    x <- if (sexe == "total") d else d[d$SEXE == sexe, , drop = FALSE]
    counts <- data.frame(
      n_celles = rep.int(1L, nrow(x)),
      n_protegits = as.integer(x$estat_valor == "protegit"),
      n_absents = as.integer(x$estat_valor == "absent")
    )
    z <- aggregate(counts, by = x[c(keys, "grup_edat")], FUN = sum)
    z$complet <- z$n_protegits == 0L & z$n_absents == 0L
    z$nivell <- nivell
    z$SEXE <- sexe
    # En cada nivell territorial ha d'haver-hi un registre per unitat-any i grup.
    n_unitats <- switch(nivell, AEB = 2563L, Barri = 803L,
                        Districte = 110L)
    stopifnot(nrow(z) == n_unitats * length(grups))

    # Retornar les mateixes columnes per a tots els nivells
    z[c(
      "nivell", "SEXE", "grup_edat",
      "n_celles", "n_protegits", "n_absents", "complet"
    )]
  }

  agregats <- do.call(rbind, lapply(c("AEB", "Barri", "Districte"),
                                    function(nivell) do.call(rbind, lapply(c("1", "2", "total"),
                                                                           function(sexe) analitzar(nivell, sexe)))
  ))

  resum <- aggregate(
    data.frame(
      unitats = rep.int(1L, nrow(agregats)),
      completes = as.integer(agregats$complet),
      amb_protegits = as.integer(agregats$n_protegits > 0L),
      amb_absents = as.integer(agregats$n_absents > 0L)
    ),
    by = agregats[c("nivell", "SEXE", "grup_edat")], FUN = sum
  )
  resum$incompletes <- resum$unitats - resum$completes
  resum$percent_completes <- round(100 * resum$completes / resum$unitats, 1)
  resum <- resum[order(match(resum$nivell, c("AEB", "Barri", "Districte")),
                       match(resum$grup_edat, grups),
                       match(resum$SEXE, c("1", "2", "total"))), ]
  rownames(resum) <- NULL

  stopifnot(
    nrow(resum) == 54L,
    all(resum$completes + resum$incompletes == resum$unitats),
    all(resum$unitats == ifelse(resum$nivell == "AEB", 2563L,
                                ifelse(resum$nivell == "Barri", 803L, 110L)))
  )

  cat("\nVALIDACIO DAT-03.4a - COBERTURA PER EDAT, SEXE I TERRITORI\n")
  print(resum, row.names = FALSE)
  cat("\nGrups provisionals: ", paste(grups, collapse = ", "), "\n", sep = "")
  cat("'No consta' exclosa dels grups d'edat: 3 registres conservats a F001.\n")
  cat("Una agregacio nomes es completa si totes les seves celles son observades.\n")
  cat("No s'han calculat totals incomplets ni modificat fitxers.\n")
  cat("Validacio completada correctament.\n")
})

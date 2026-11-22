# DAT-03.3c - Contrast entre F001 harmonitzada i denominadors oficials
# Barcelona, 2015-2025 | AEB x any x sexe
# No reconstrueix valors protegits ni assimila les combinacions absents a zero.
# No modifica ni desa cap fitxer. Mostra resultats agregats per any.

local({
  ruta_f001 <- "dades/intermedies/F001_harmonitzada_2015_2025.rds"
  ruta_den <- "dades/intermedies/F001_denominadors_AEB_2015_2025.rds"
  if (!all(file.exists(c(ruta_f001, ruta_den)))) {
    stop("Cal disposar dels dos fitxers RDS de DAT-03.3a i DAT-03.3b.")
  }
  f001 <- readRDS(ruta_f001)
  den <- readRDS(ruta_den)
  claus <- c("any", "Codi_Districte", "Codi_Barri", "AEB", "SEXE")

  # Validacions estructurals basiques: la validacio completa ja es va fer.
  stopifnot(
    all(c(claus, "EDAT_Q", "valor", "estat_valor") %in% names(f001)),
    all(c(claus, "poblacio", "id_font") %in% names(den)),
    nrow(f001) == 107649L,
    nrow(den) == 7689L,
    !anyNA(f001[c(claus, "EDAT_Q", "estat_valor")]),
    !anyNA(den[c(claus, "poblacio")]),
    !anyDuplicated(f001[c(claus, "EDAT_Q")]),
    !anyDuplicated(den[claus]),
    setequal(f001$any, 2015:2025),
    setequal(den$any, 2015:2025),
    setequal(f001$SEXE, c("1", "2")),
    setequal(den$SEXE, c("1", "2", "total")),
    all(f001$estat_valor %in% c("observat", "protegit", "absent")),
    all(is.na(f001$valor) == (f001$estat_valor != "observat")),
    all(is.finite(f001$valor[f001$estat_valor == "observat"])),
    all(f001$valor[f001$estat_valor == "observat"] >= 0),
    all(den$poblacio >= 0)
  )

  # Agregar nomes recomptes observats; conservar per separat les mancances.
  agregat <- aggregate(
    data.frame(
      subtotal_observat = ifelse(is.na(f001$valor), 0, f001$valor),
      n_protegits = as.integer(f001$estat_valor == "protegit"),
      n_absents = as.integer(f001$estat_valor == "absent")
    ),
    by = f001[claus], FUN = sum
  )
  den_sexe <- den[den$SEXE %in% c("1", "2"),
                  c(claus, "poblacio"), drop = FALSE]
  contrast <- merge(agregat, den_sexe, by = claus, all = TRUE)
  stopifnot(nrow(contrast) == 5126L, !anyNA(contrast))

  contrast$diferencia <- contrast$poblacio - contrast$subtotal_observat
  complet <- contrast$n_protegits == 0L & contrast$n_absents == 0L

  # Condicions necessaries, sense deduir valors individuals.
  # Si no hi ha combinacions absents, cada cel.la '..' representa < 5.
  anomalies <- c(
    subtotal_superior_al_total = sum(contrast$diferencia < 0),
    diferencia_en_grups_complets = sum(complet & contrast$diferencia != 0),
    fora_limit_sense_absents = sum(
      contrast$n_absents == 0L &
        contrast$diferencia > 4 * contrast$n_protegits
    )
  )

  resum <- aggregate(
    data.frame(
      aeb_sexe = rep.int(1L, nrow(contrast)),
      complets = as.integer(complet),
      amb_protegits = as.integer(contrast$n_protegits > 0L),
      amb_absents = as.integer(contrast$n_absents > 0L),
      subtotal_observat = contrast$subtotal_observat,
      poblacio_oficial = contrast$poblacio,
      diferencia = contrast$diferencia
    ),
    by = list(any = contrast$any), FUN = sum
  )
  resum <- resum[order(resum$any), , drop = FALSE]
  rownames(resum) <- NULL

  cat("\nVALIDACIO DAT-03.3c - CONTRAST F001 I DENOMINADORS\n")
  print(resum, row.names = FALSE)
  cat("\nCONTROLS DE COHERENCIA (nombre de casos)\n")
  print(anomalies)
  cat("Comparacions AEB-any-sexe:", nrow(contrast), "\n")
  cat("Fitxers originals i intermedis modificats: NO\n")

  if (any(anomalies > 0L)) {
    stop("Hi ha diferencies que requereixen revisio abans de continuar.")
  }
  cat("Validacio completada correctament.\n")
})

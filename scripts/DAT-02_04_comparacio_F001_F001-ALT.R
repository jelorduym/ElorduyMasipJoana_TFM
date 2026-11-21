# ==========================================
# DAT-02.4 - Comparació de F001 i F001-ALT
# Font: Open Data BCN
# Període d'estudi: 2015-2025
# ==========================================
#
# Cada parell de CSV anuals es llegeix una sola vegada.
# Es conserven les cinc taules i les validacions essencials.

# 1. Configuració i funcions auxiliars
anys <- 2015:2025
claus <- c(
  "Data_Referencia", "Codi_Districte", "Codi_Barri",
  "AEB", "SEXE", "EDAT_Q"
)

llegir_font <- function(any, font) {
  stopifnot(font %in% c("F001", "F001-ALT"))
  dataset <- if (font == "F001") {
    "pad_mdba_sexe_edat-q"
  } else {
    "pad_mdba_sexe_edat-1"
  }
  fitxer <- file.path(
    "dades/originals", font, paste0(any, "_", dataset, ".csv")
  )
  stopifnot(file.exists(fitxer))
  read.csv(
    fitxer,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )
}

obtenir_territoris <- function(d) {
  unique(paste(
    d$Codi_Districte, d$Codi_Barri, d$AEB,
    sep = "|"
  ))
}

territoris_base <- obtenir_territoris(llegir_font(2015, "F001"))

# 2. Comparar les dues fonts per anualitat
analitzar_any <- function(any) {
  q <- llegir_font(any, "F001")
  alt <- llegir_font(any, "F001-ALT")
  stopifnot(
    all(claus %in% names(q)),
    all(c("EDAT_1", "Valor") %in% names(alt)),
    !anyDuplicated(q[claus])
  )

  territoris_q <- obtenir_territoris(q)
  territoris_alt <- obtenir_territoris(alt)

  comparabilitat <- data.frame(
    any = any,
    territoris_F001 = length(territoris_q),
    territoris_ALT = length(territoris_alt),
    territoris_nomes_F001 = length(
      setdiff(territoris_q, territoris_alt)
    ),
    territoris_nomes_ALT = length(
      setdiff(territoris_alt, territoris_q)
    ),
    territoris_coincidents = setequal(territoris_q, territoris_alt),
    sexes_coincidents = setequal(unique(q$SEXE), unique(alt$SEXE)),
    dates_correctes = (
      identical(unique(q$Data_Referencia), paste0(any, "-01-01")) &&
        identical(unique(alt$Data_Referencia), paste0(any, "-01-01"))
    )
  )

  estabilitat <- data.frame(
    any = any,
    f001_coincidents = setequal(territoris_base, territoris_q),
    alt_coincidents = setequal(territoris_base, territoris_alt),
    f001_absents = length(setdiff(territoris_base, territoris_q)),
    f001_nous = length(setdiff(territoris_q, territoris_base)),
    alt_absents = length(setdiff(territoris_base, territoris_alt)),
    alt_nous = length(setdiff(territoris_alt, territoris_base))
  )

  # Edats simples: 0-99, 100 (>=100 anys), 101 (No consta).
  edats <- suppressWarnings(as.integer(alt$EDAT_1))
  stopifnot(!anyNA(edats), all(edats %in% 0:101))
  alt$EDAT_Q <- as.character(
    ifelse(edats == 101L, 21L, pmin(edats %/% 5L, 20L))
  )
  stopifnot(
    all(grepl("^[0-9]+$", alt$Valor) | alt$Valor == ".."),
    all(grepl("^[0-9]+$", q$Valor) | q$Valor == "..")
  )

  alt$n_registres <- 1L
  alt$n_numerics <- as.integer(grepl("^[0-9]+$", alt$Valor))
  alt$n_protegits <- as.integer(alt$Valor == "..")
  alt$valor_suma <- ifelse(
    alt$n_numerics == 1L, suppressWarnings(as.numeric(alt$Valor)), 0
  )

  # Reunir una sola vegada les edats simples en grups quinquennals.
  agregat <- aggregate(
    alt[c("n_registres", "n_numerics", "n_protegits", "valor_suma")],
    by = alt[claus],
    FUN = sum
  )
  comparacio <- merge(
    q[c(claus, "Valor")], agregat,
    by = claus, all.x = TRUE
  )
  stopifnot(nrow(comparacio) == nrow(q))

  esperades <- ifelse(
    as.integer(comparacio$EDAT_Q) <= 19L, 5L, 1L
  )
  q_protegit <- comparacio$Valor == ".."
  sense_alt <- is.na(comparacio$n_registres)
  alt_incomplet <- !sense_alt & comparacio$n_registres < esperades
  alt_excessiu <- !sense_alt & comparacio$n_registres > esperades
  alt_protegit <- !sense_alt & comparacio$n_protegits > 0L

  comparables <- (
    !sense_alt &
      comparacio$n_registres == esperades &
      comparacio$n_numerics == esperades &
      grepl("^[0-9]+$", comparacio$Valor)
  )
  stopifnot(!anyNA(comparables))
  diferencies <- (
    comparacio$valor_suma[comparables] -
      as.numeric(comparacio$Valor[comparables])
  )

  comparacio_demografica <- data.frame(
    any = any,
    grups_comparables = sum(comparables),
    grups_coincidents = sum(diferencies == 0),
    grups_diferents = sum(diferencies != 0),
    pct_coincidencia = if (length(diferencies) > 0L) {
      round(100 * mean(diferencies == 0), 2)
    } else NA_real_,
    diferencia_maxima = if (length(diferencies) > 0L) {
      max(abs(diferencies))
    } else NA_real_
  )

  altres_casos <- (
    !comparables &
      !(q_protegit | sense_alt | alt_incomplet |
          alt_excessiu | alt_protegit)
  )

  # Causes excloents: primer protecció a ALT, després a F001,
  # després absència d'alguna edat simple sense protecció.
  causa_ALT_protegit <- !comparables & alt_protegit
  causa_F001_protegit <- !comparables & !alt_protegit & q_protegit
  causa_ALT_incomplet <- (
    !comparables & !alt_protegit &
      !q_protegit & alt_incomplet
  )
  causa_restant <- (
    !comparables & !causa_ALT_protegit &
      !causa_F001_protegit & !causa_ALT_incomplet
  )
  stopifnot(
    sum(causa_ALT_protegit, causa_F001_protegit,
        causa_ALT_incomplet, causa_restant) == sum(!comparables)
  )

  n_grups_coincidents <- nrow(
    merge(agregat[claus], q[claus], by = claus)
  )
  cobertura_demografica <- data.frame(
    any = any,
    grups_F001 = nrow(q),
    comparables = sum(comparables),
    no_comparables = sum(!comparables),
    F001_protegits = sum(q_protegit),
    ALT_sense_grup = sum(sense_alt),
    ALT_incomplets = sum(alt_incomplet),
    ALT_protegits = sum(alt_protegit),
    ALT_excessius = sum(alt_excessiu),
    ALT_sense_F001 = nrow(agregat) - n_grups_coincidents,
    altres_casos = sum(altres_casos),
    causa_ALT_protegit = sum(causa_ALT_protegit),
    causa_F001_protegit = sum(causa_F001_protegit),
    causa_ALT_incomplet = sum(causa_ALT_incomplet),
    causa_restant = sum(causa_restant)
  )

  # Els grups incomplets es documenten, però mai no s'imputen a zero.
  index_incomplets <- which(
    !sense_alt & alt_incomplet &
      comparacio$n_protegits == 0L &
      grepl("^[0-9]+$", comparacio$Valor)
  )
  detall_incomplets <- comparacio[
    index_incomplets,
    c(claus, "Valor", "n_registres", "n_protegits", "valor_suma"),
    drop = FALSE
  ]
  detall_incomplets$any <- any
  detall_incomplets$edats_esperades <- esperades[index_incomplets]
  detall_incomplets$diferencia <- (
    as.numeric(detall_incomplets$Valor) -
      detall_incomplets$valor_suma
  )
  stopifnot(
    nrow(detall_incomplets) == cobertura_demografica$causa_ALT_incomplet
  )

  list(
    comparabilitat = comparabilitat,
    estabilitat_territorial = estabilitat,
    comparacio_demografica = comparacio_demografica,
    cobertura_demografica = cobertura_demografica,
    detall_incomplets = detall_incomplets
  )
}

# 3. Reunir els resultats anuals
resultats <- lapply(anys, analitzar_any)

apilar <- function(nom) {
  do.call(rbind, lapply(resultats, `[[`, nom))
}

comparabilitat <- apilar("comparabilitat")
estabilitat_territorial <- apilar("estabilitat_territorial")
comparacio_demografica <- apilar("comparacio_demografica")
cobertura_demografica <- apilar("cobertura_demografica")
detall_incomplets <- apilar("detall_incomplets")

# 4. Validacions globals
stopifnot(
  all(comparabilitat$territoris_coincidents),
  all(comparabilitat$sexes_coincidents),
  all(comparabilitat$dates_correctes),
  all(estabilitat_territorial$f001_coincidents),
  all(estabilitat_territorial$alt_coincidents),
  sum(comparacio_demografica$grups_diferents) == 0L,
  identical(
    cobertura_demografica$comparables,
    comparacio_demografica$grups_comparables
  ),
  nrow(detall_incomplets) ==
    sum(cobertura_demografica$causa_ALT_incomplet),
  all(detall_incomplets$diferencia == 0),
  sum(cobertura_demografica$comparables +
        cobertura_demografica$no_comparables) ==
    sum(cobertura_demografica$grups_F001)
)

# Regressió sobre els fitxers originals ja validats a DAT-02.
# Si el portal modifica les dades, cal revisar els MD5 i els resultats.
stopifnot(
  sum(cobertura_demografica$grups_F001) == 105580L,
  sum(cobertura_demografica$comparables) == 90739L,
  sum(cobertura_demografica$no_comparables) == 14841L,
  nrow(detall_incomplets) == 60L
)

causes <- c(
  "causa_ALT_protegit", "causa_F001_protegit",
  "causa_ALT_incomplet", "causa_restant"
)
stopifnot(
  sum(colSums(cobertura_demografica[causes])) ==
    sum(cobertura_demografica$no_comparables)
)

# 5. Desar les mateixes cinc taules de DAT-02.4
dir.create("metadades", recursive = TRUE, showWarnings = FALSE)

taules <- list(
  comparacio_territorial = comparabilitat,
  estabilitat_territorial = estabilitat_territorial,
  comparacio_demografica = comparacio_demografica,
  cobertura_demografica = cobertura_demografica,
  detall_incomplets = detall_incomplets
)
rutes <- file.path(
  "metadades",
  paste0(names(taules), "_F001_F001-ALT.csv")
)
for (i in seq_along(taules)) {
  write.csv(
    taules[[i]], rutes[i],
    row.names = FALSE, fileEncoding = "UTF-8"
  )
}

# Les notes ja revisades manualment no es reescriuen.
ruta_notes <- "metadades/notes_comparacio_F001_F001-ALT.md"
if (!file.exists(ruta_notes)) {
  notes <- c(
    "# Comparació de F001 i F001-ALT",
    "",
    "Fonts: Open Data BCN. Període: 2015-2025.",
    "",
    "## Validacions",
    "- Mateixos 233 codis d'AEB en les dues fonts i els 11 anys.",
    "- Coincidència exacta en tots els grups plenament comparables.",
    paste0("- Grups F001: ", sum(cobertura_demografica$grups_F001), "."),
    paste0("- Grups comparables: ", sum(cobertura_demografica$comparables), "."),
    paste0("- Grups incomplets sense protecció i amb suma coincident: ",
           nrow(detall_incomplets), "."),
    "- F001 es manté com a font principal.",
    "- Els símbols .. i els registres absents no s'imputen a zero.",
    "",
    "## Limitacions pendents",
    "- Significat dels registres d'edat simple absents.",
    "- Completitud de les combinacions territorials i d'edat.",
    "- Efecte dels valors protegits en els indicadors.",
    "- Geometries temporals no necessàriament estables (DAT-02.5)."
  )
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

# 6. Resum final
cat("\nVALIDACIÓ FINAL DAT-02.4\n")
cat("Grups F001:", sum(cobertura_demografica$grups_F001), "\n")
cat("Grups plenament comparables:",
    sum(cobertura_demografica$comparables), "\n")
cat("Grups amb diferències:",
    sum(comparacio_demografica$grups_diferents), "\n")
cat("Grups incomplets sense protecció:",
    nrow(detall_incomplets), "\n")
cat("Grups no comparables:",
    sum(cobertura_demografica$no_comparables), "\n")
cat("Taules verificades:",
    sum(file.exists(rutes)), "de", length(rutes), "\n")
cat("Notes disponibles:", file.exists(ruta_notes), "\n")

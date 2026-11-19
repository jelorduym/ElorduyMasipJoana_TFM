# ==========================================
# DAT-02.4a - Comparació estructural i territorial
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

anys <- 2015:2025

# 1. Definir la lectura dels fitxers
llegir_font <- function(any, font) {

  dataset <- if (font == "F001") {
    "pad_mdba_sexe_edat-q"
  } else {
    "pad_mdba_sexe_edat-1"
  }

  fitxer <- file.path(
    "dades/originals", font,
    paste0(any, "_", dataset, ".csv")
  )

  read.csv(
    fitxer,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )
}

# 2. Definir les identificacions territorials
obtenir_territoris <- function(d) {

  unique(paste(
    d$Codi_Districte,
    d$Codi_Barri,
    d$AEB,
    sep = "|"
  ))
}

# 3. Comparar les dues fonts per any
comparar_any <- function(any) {

  d_q <- llegir_font(any, "F001")
  d_1 <- llegir_font(any, "F001-ALT")

  territoris_q <- obtenir_territoris(d_q)
  territoris_1 <- obtenir_territoris(d_1)

  data.frame(
    any = any,
    territoris_F001 = length(territoris_q),
    territoris_ALT = length(territoris_1),
    territoris_nomes_F001 = length(
      setdiff(territoris_q, territoris_1)
    ),
    territoris_nomes_ALT = length(
      setdiff(territoris_1, territoris_q)
    ),
    territoris_coincidents = setequal(
      territoris_q, territoris_1
    ),
    sexes_coincidents = setequal(
      unique(d_q$SEXE), unique(d_1$SEXE)
    ),
    dates_correctes = (
      identical(
        unique(d_q$Data_Referencia),
        paste0(any, "-01-01")
      ) &&
        identical(
          unique(d_1$Data_Referencia),
          paste0(any, "-01-01")
        )
    )
  )
}

# 4. Aplicar la comparació a tots els anys
comparabilitat <- do.call(
  rbind,
  lapply(anys, comparar_any)
)

print(comparabilitat, row.names = FALSE)

# 5. Comprovar els identificadors entre 2015 i 2025
territoris_2015 <- obtenir_territoris(
  llegir_font(2015, "F001")
)

territoris_2025 <- obtenir_territoris(
  llegir_font(2025, "F001")
)

# 6. Resum de comprovacions
cat("\nCOMPARACIÓ ESTRUCTURAL I TERRITORIAL\n")

cat("Anys amb territoris diferents entre fonts:",
    sum(!comparabilitat$territoris_coincidents), "\n")

cat("Anys amb codis de sexe diferents:",
    sum(!comparabilitat$sexes_coincidents), "\n")

cat("Anys amb dates incorrectes:",
    sum(!comparabilitat$dates_correctes), "\n")

cat("Territoris només presents el 2015:",
    length(setdiff(
      territoris_2015, territoris_2025
    )), "\n")

cat("Territoris només presents el 2025:",
    length(setdiff(
      territoris_2025, territoris_2015
    )), "\n")


# ==========================================
# DAT-02.4a - Estabilitat temporal dels identificadors
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Definir els territoris de referència (2015)
territoris_base <- obtenir_territoris(
  llegir_font(2015, "F001")
)

# 2. Comparar cada any amb el 2015
comprovar_estabilitat <- function(any) {

  territoris_q <- obtenir_territoris(
    llegir_font(any, "F001")
  )

  territoris_alt <- obtenir_territoris(
    llegir_font(any, "F001-ALT")
  )

  data.frame(
    any = any,
    f001_coincidents = setequal(
      territoris_base, territoris_q
    ),
    alt_coincidents = setequal(
      territoris_base, territoris_alt
    ),
    f001_absents = length(
      setdiff(territoris_base, territoris_q)
    ),
    f001_nous = length(
      setdiff(territoris_q, territoris_base)
    ),
    alt_absents = length(
      setdiff(territoris_base, territoris_alt)
    ),
    alt_nous = length(
      setdiff(territoris_alt, territoris_base)
    )
  )
}

# 3. Aplicar la comprovació a tots els anys
estabilitat_territorial <- do.call(
  rbind,
  lapply(anys, comprovar_estabilitat)
)

print(estabilitat_territorial, row.names = FALSE)

# 4. Resum final
cat("\nESTABILITAT TEMPORAL\n")

cat("Anys amb diferències a F001:",
    sum(!estabilitat_territorial$f001_coincidents), "\n")

cat("Anys amb diferències a F001-ALT:",
    sum(!estabilitat_territorial$alt_coincidents), "\n")


# ==========================================
# DAT-02.4b - Comparació demogràfica
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Definir les claus de comparació
claus <- c(
  "Data_Referencia", "Codi_Districte",
  "Codi_Barri", "AEB", "SEXE", "EDAT_Q"
)

# 2. Comparar els valors per any
comparar_poblacio <- function(any) {

  d_q <- llegir_font(any, "F001")
  d_1 <- llegir_font(any, "F001-ALT")

  # Comprovar els codis d'edat simple
  edats <- suppressWarnings(
    as.integer(d_1$EDAT_1)
  )

  stopifnot(
    !anyNA(edats),
    all(edats %in% 0:101)
  )

  # Agrupar les edats simples
  d_1$EDAT_Q <- as.character(
    ifelse(
      edats == 101,
      21,
      pmin(edats %/% 5, 20)
    )
  )

  # Identificar els valors numèrics
  d_1$valor_numeric <- suppressWarnings(
    as.numeric(d_1$Valor)
  )

  d_1$fila <- 1L

  d_1$amb_valor <- as.integer(
    !is.na(d_1$valor_numeric)
  )

  d_1$valor_suma <- ifelse(
    is.na(d_1$valor_numeric),
    0,
    d_1$valor_numeric
  )

  # 3. Agregar les edats simples
  agregat <- aggregate(
    d_1[c("fila", "amb_valor", "valor_suma")],
    by = d_1[claus],
    FUN = sum
  )

  # Nombre de categories necessàries
  agregat$files_esperades <- ifelse(
    as.integer(agregat$EDAT_Q) <= 19,
    5L,
    1L
  )

  # 4. Comparar amb la font quinquennal
  comparacio <- merge(
    agregat,
    d_q[c(claus, "Valor")],
    by = claus,
    all = TRUE
  )

  valor_q <- suppressWarnings(
    as.numeric(comparacio$Valor)
  )

  # Comparar només grups complets i numèrics
  comparables <- (
    !is.na(comparacio$fila) &
      !is.na(comparacio$files_esperades) &
      comparacio$fila == comparacio$files_esperades &
      comparacio$amb_valor == comparacio$fila &
      !is.na(valor_q)
  )

  diferencies <- (
    comparacio$valor_suma[comparables] -
      valor_q[comparables]
  )

  # 5. Resum anual
  data.frame(
    any = any,
    grups_comparables = sum(comparables),
    grups_coincidents = sum(diferencies == 0),
    grups_diferents = sum(diferencies != 0),
    pct_coincidencia = if (length(diferencies) > 0) {
      round(100 * mean(diferencies == 0), 2)
    } else {
      NA_real_
    },
    diferencia_maxima = if (length(diferencies) > 0) {
      max(abs(diferencies))
    } else {
      NA_real_
    }
  )
}

# 6. Aplicar la comparació als onze anys
comparacio_demografica <- do.call(
  rbind,
  lapply(anys, comparar_poblacio)
)

print(comparacio_demografica, row.names = FALSE)

# 7. Resum final
cat("\nCOMPARACIÓ DEMOGRÀFICA\n")

cat("Grups comparables:",
    sum(comparacio_demografica$grups_comparables), "\n")

cat("Grups coincidents:",
    sum(comparacio_demografica$grups_coincidents), "\n")

cat("Grups amb diferències:",
    sum(comparacio_demografica$grups_diferents), "\n")


# ==========================================
# DAT-02.4c - Anàlisi de grups no comparables
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Definir les claus de comparació
claus_comp <- c(
  "Data_Referencia", "Codi_Districte",
  "Codi_Barri", "AEB", "SEXE", "EDAT_Q"
)

# 2. Analitzar els grups per any
analitzar_cobertura <- function(any) {

  d_q <- llegir_font(any, "F001")
  d_1 <- llegir_font(any, "F001-ALT")

  # Agrupar els codis d'edat simple
  edats <- as.integer(d_1$EDAT_1)

  stopifnot(
    !anyNA(edats),
    all(edats %in% 0:101)
  )

  d_1$EDAT_Q <- as.character(
    ifelse(edats == 101, 21, pmin(edats %/% 5, 20))
  )

  # Identificar registres i valors
  d_1$n_registres <- 1L

  d_1$n_numerics <- as.integer(
    grepl("^[0-9]+$", d_1$Valor)
  )

  d_1$n_protegits <- as.integer(
    d_1$Valor == ".."
  )

  # 3. Agregar els registres d'edat simple
  agregat <- aggregate(
    d_1[c(
      "n_registres", "n_numerics", "n_protegits"
    )],
    by = d_1[claus_comp],
    FUN = sum
  )

  # 4. Comparar la cobertura amb F001
  comparacio <- merge(
    d_q[c(claus_comp, "Valor")],
    agregat,
    by = claus_comp,
    all.x = TRUE
  )

  stopifnot(nrow(comparacio) == nrow(d_q))

  # Nombre d'edats esperades per grup
  esperades <- ifelse(
    as.integer(comparacio$EDAT_Q) <= 19,
    5L, 1L
  )

  # Identificar les causes
  q_protegit <- comparacio$Valor == ".."

  sense_alt <- is.na(comparacio$n_registres)

  alt_incomplet <- (
    !sense_alt &
      comparacio$n_registres < esperades
  )

  alt_excessiu <- (
    !sense_alt &
      comparacio$n_registres > esperades
  )

  alt_protegit <- (
    !sense_alt &
      comparacio$n_protegits > 0
  )

  # Grups plenament comparables
  comparables <- (
    !sense_alt &
      comparacio$n_registres == esperades &
      comparacio$n_numerics == esperades &
      grepl("^[0-9]+$", comparacio$Valor)
  )

  # Casos no explicats per les causes anteriors
  altres_casos <- (
    !comparables &
      !(q_protegit | sense_alt |
          alt_incomplet | alt_excessiu |
          alt_protegit)
  )


  # Classificar els grups no comparables
  causa_alt_protegit <- !comparables & alt_protegit

  causa_f001_protegit <- (
    !comparables & !alt_protegit & q_protegit
  )

  causa_alt_incomplet <- (
    !comparables & !alt_protegit &
      !q_protegit & alt_incomplet
  )

  causa_restant <- (
    !comparables &
      !causa_alt_protegit &
      !causa_f001_protegit &
      !causa_alt_incomplet
  )

  stopifnot(
    sum(causa_alt_protegit) +
      sum(causa_f001_protegit) +
      sum(causa_alt_incomplet) +
      sum(causa_restant) == sum(!comparables)
  )

  # Grups de F001-ALT sense correspondència a F001
  coincidents <- merge(
    agregat[claus_comp],
    d_q[claus_comp],
    by = claus_comp
  )

  # 5. Resum anual
  data.frame(
    any = any,
    grups_F001 = nrow(d_q),
    comparables = sum(comparables),
    no_comparables = sum(!comparables),
    F001_protegits = sum(q_protegit),
    ALT_sense_grup = sum(sense_alt),
    ALT_incomplets = sum(alt_incomplet),
    ALT_protegits = sum(alt_protegit),
    ALT_excessius = sum(alt_excessiu),
    ALT_sense_F001 = nrow(agregat) -
      nrow(coincidents),
    altres_casos = sum(altres_casos),
    causa_ALT_protegit = sum(causa_alt_protegit),
    causa_F001_protegit = sum(causa_f001_protegit),
    causa_ALT_incomplet = sum(causa_alt_incomplet),
    causa_restant = sum(causa_restant)
  )
}

# 6. Aplicar l'anàlisi als onze anys
cobertura_demografica <- do.call(
  rbind,
  lapply(anys, analitzar_cobertura)
)

print(cobertura_demografica, row.names = FALSE)

# 7. Verificar la coherència amb DAT-02.4b
stopifnot(
  identical(
    cobertura_demografica$comparables,
    comparacio_demografica$grups_comparables
  )
)

# 8. Resum final
cat("\nCOBERTURA DEMOGRÀFICA\n")

cat("Total grups F001:",
    sum(cobertura_demografica$grups_F001), "\n")

cat("Grups comparables:",
    sum(cobertura_demografica$comparables), "\n")

cat("Grups no comparables:",
    sum(cobertura_demografica$no_comparables), "\n")

cat("Grups protegits a F001:",
    sum(cobertura_demografica$F001_protegits), "\n")

cat("Grups amb valors protegits a F001-ALT:",
    sum(cobertura_demografica$ALT_protegits), "\n")

cat("Grups incomplets a F001-ALT:",
    sum(cobertura_demografica$ALT_incomplets), "\n")

cat("Grups sense correspondència a F001-ALT:",
    sum(cobertura_demografica$ALT_sense_grup), "\n")

cat("Altres casos no explicats:",
    sum(cobertura_demografica$altres_casos), "\n")

# 9. Resum de causes excloents
cat("\nCAUSES DELS GRUPS NO COMPARABLES\n")

columnes_causes <- c(
  "causa_ALT_protegit",
  "causa_F001_protegit",
  "causa_ALT_incomplet",
  "causa_restant"
)

resum_causes <- colSums(
  cobertura_demografica[, columnes_causes]
)

print(resum_causes)

cat("Total classificat:",
    sum(resum_causes), "\n")

stopifnot(
  sum(resum_causes) ==
    sum(cobertura_demografica$no_comparables)
)


# ==========================================
# DAT-02.4c - Diagnòstic de grups incomplets
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Identificar els grups incomplets
diagnosticar_incomplets <- function(any) {

  d_q <- llegir_font(any, "F001")
  d_1 <- llegir_font(any, "F001-ALT")

  edats <- as.integer(d_1$EDAT_1)

  stopifnot(
    !anyNA(edats),
    all(edats %in% 0:101)
  )

  d_1$EDAT_Q <- as.character(
    ifelse(edats == 101, 21, pmin(edats %/% 5, 20))
  )

  # Preparar els valors
  d_1$n_registres <- 1L
  d_1$n_protegits <- as.integer(d_1$Valor == "..")

  d_1$valor_numeric <- suppressWarnings(
    as.numeric(d_1$Valor)
  )

  d_1$valor_suma <- ifelse(
    is.na(d_1$valor_numeric),
    0,
    d_1$valor_numeric
  )

  # 2. Agregar les edats simples
  agregat <- aggregate(
    d_1[c(
      "n_registres", "n_protegits", "valor_suma"
    )],
    by = d_1[claus_comp],
    FUN = sum
  )

  comparacio <- merge(
    d_q[c(claus_comp, "Valor")],
    agregat,
    by = claus_comp,
    all.x = TRUE
  )

  esperades <- ifelse(
    as.integer(comparacio$EDAT_Q) <= 19,
    5L, 1L
  )

  # 3. Seleccionar grups incomplets sense protecció
  incomplets <- which(
    !is.na(comparacio$n_registres) &
      comparacio$n_registres < esperades &
      comparacio$n_protegits == 0 &
      grepl("^[0-9]+$", comparacio$Valor)
  )

  resultat <- comparacio[incomplets, , drop = FALSE]

  resultat$any <- any
  resultat$edats_esperades <- esperades[incomplets]

  resultat$diferencia <- (
    as.numeric(resultat$Valor) -
      resultat$valor_suma
  )

  resultat
}

# 4. Analitzar tots els anys
detall_incomplets <- do.call(
  rbind,
  lapply(anys, diagnosticar_incomplets)
)

stopifnot(
  nrow(detall_incomplets) ==
    sum(cobertura_demografica$causa_ALT_incomplet)
)

# 5. Resum de comprovacions
cat("\nDIAGNÒSTIC DE GRUPS INCOMPLETS\n")

cat("Grups incomplets:",
    nrow(detall_incomplets), "\n")

cat("Grups amb suma coincident:",
    sum(detall_incomplets$diferencia == 0), "\n")

cat("Grups amb suma diferent:",
    sum(detall_incomplets$diferencia != 0), "\n")

cat("Distribució per any:\n")
print(table(detall_incomplets$any))

cat("\nExemples de grups incomplets:\n")

print(
  head(
    detall_incomplets[
      , c(
        "any", "Codi_Barri", "AEB",
        "SEXE", "EDAT_Q", "Valor",
        "n_registres", "edats_esperades",
        "valor_suma", "diferencia"
      )
    ],
    10
  ),
  row.names = FALSE
)


# ==========================================
# DAT-02.4d - Documentació de la comparació
# Fonts: F001 i F001-ALT - Open Data BCN
# Període: 2015-2025
# ==========================================

# 1. Verificar els resultats
stopifnot(
  all(comparabilitat$territoris_coincidents),
  all(estabilitat_territorial$f001_coincidents),
  all(estabilitat_territorial$alt_coincidents),
  sum(comparacio_demografica$grups_diferents) == 0,
  nrow(detall_incomplets) ==
    sum(cobertura_demografica$causa_ALT_incomplet),
  all(detall_incomplets$diferencia == 0),
  sum(cobertura_demografica$comparables) +
    sum(cobertura_demografica$no_comparables) ==
    sum(cobertura_demografica$grups_F001)
)

# 2. Desar les taules de resultats
carpeta <- "metadades"

dir.create(
  carpeta,
  recursive = TRUE,
  showWarnings = FALSE
)

taules <- list(
  comparacio_territorial = comparabilitat,
  estabilitat_territorial = estabilitat_territorial,
  comparacio_demografica = comparacio_demografica,
  cobertura_demografica = cobertura_demografica,
  detall_incomplets = detall_incomplets
)

rutes <- file.path(
  carpeta,
  paste0(
    names(taules),
    "_F001_F001-ALT.csv"
  )
)

for (i in seq_along(taules)) {

  write.csv(
    taules[[i]],
    rutes[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# 3. Calcular el resum
total <- sum(cobertura_demografica$grups_F001)

comparables <- sum(
  cobertura_demografica$comparables
)

incomplets <- nrow(detall_incomplets)

protegits <- sum(
  cobertura_demografica$causa_ALT_protegit
)

# 4. Documentar els resultats
ruta_notes <- file.path(
  carpeta,
  "notes_comparacio_F001_F001-ALT.md"
)

if (!file.exists(ruta_notes)) {

  notes <- c(
    "# Comparació de F001 i F001-ALT",
    "",
    "Fonts: Open Data BCN.",
    "Període: 2015-2025.",
    "",
    "## Comparació territorial",
    "",
    "- 233 identificadors AEB per any.",
    "- Coincidència dels identificadors entre fonts.",
    "- Estabilitat dels codis entre 2015 i 2025.",
    "",
    "## Comparació demogràfica",
    "",
    paste0("- Grups F001: ", total, "."),
    paste0("- Comparables: ", comparables, "."),
    "- Tots els grups plenament comparables coincideixen.",
    paste0("- Grups incomplets amb suma coincident: ",
           incomplets, "."),
    paste0("- Grups exclosos amb protecció a F001-ALT: ",
           protegits, "."),
    "",
    "## Interpretació",
    "",
    "- F001 es manté com a font principal.",
    "- F001-ALT es conserva com a font complementària.",
    "- Les categories de protecció i incompletitud",
    "  poden coincidir en un mateix grup.",
    "- Les absències d'edats simples no s'imputen a zero.",
    "- Es conserven els fitxers originals.",
    "",
    "## Comprovacions pendents",
    "",
    "- Delimitacions geogràfiques dels AEB.",
    "- Correspondència documental completa dels codis",
    "  d'edat quinquennal segons pad_dimensions.",
    "- Significat dels registres d'edat simple absents.",
    "- Efecte dels valors protegits en els indicadors.",
    "- Completitud de les combinacions territorials.",
    "- Validació de l'agregació per barri i districte."
  )

  writeLines(
    notes,
    ruta_notes,
    useBytes = TRUE
  )
}

# 5. Verificació final
cat("\nDOCUMENTACIÓ DAT-02.4\n")

cat("Taules generades:",
    sum(file.exists(rutes)), "\n")

cat("Notes metodològiques:",
    file.exists(ruta_notes), "\n")

cat("Grups analitzats:", total, "\n")

cat("Grups comparables:", comparables, "\n")

cat("Grups incomplets amb suma coincident:",
    incomplets, "\n")

cat("Grups exclosos per protecció:",
    protegits, "\n")

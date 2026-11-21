# ==========================================
# DAT-02.6 - Completitud i valors protegits de F001
# Fonts: Open Data BCN, F001 i F001-ALT
# Període d'estudi: 2015-2025
# ==========================================

# 1. Configuració i lectura
anys <- 2015:2025
edats_q <- as.character(0:20)
camps_territori <- c("Codi_Districte", "Codi_Barri", "AEB")
claus <- c(camps_territori, "SEXE", "EDAT_Q")

llegir_font <- function(any, alternativa = FALSE) {
  font <- if (alternativa) "F001-ALT" else "F001"
  conjunt <- if (alternativa) "pad_mdba_sexe_edat-1" else "pad_mdba_sexe_edat-q"
  ruta <- file.path("dades/originals", font, paste0(any, "_", conjunt, ".csv"))
  stopifnot(file.exists(ruta))
  read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
}

obtenir_clau <- function(dades) {
  stopifnot(all(claus %in% names(dades)))
  do.call(paste, c(dades[claus], sep = "|"))
}

# 2. Un sol recorregut anual per a totes les validacions
analitzar_any <- function(any) {
  f001 <- llegir_font(any)
  stopifnot(
    all(c(claus, "Data_Referencia", "Valor") %in% names(f001)),
    !anyNA(f001[c(claus, "Data_Referencia", "Valor")]),
    !anyDuplicated(f001[claus]),
    identical(unique(f001$Data_Referencia), paste0(any, "-01-01")),
    setequal(unique(f001$SEXE), c("1", "2")),
    all(f001$EDAT_Q %in% c(edats_q, "21"))
  )

  territoris <- unique(f001[camps_territori])
  stopifnot(nrow(territoris) == 233L)

  # Graella completa: AEB x sexe x grups d'edat 0-20.
  graella <- merge(
    territoris,
    expand.grid(SEXE = c("1", "2"), EDAT_Q = edats_q,
                stringsAsFactors = FALSE),
    by = NULL
  )
  observats <- f001[f001$EDAT_Q %in% edats_q, claus, drop = FALSE]
  absencies <- graella[
    !(obtenir_clau(graella) %in% obtenir_clau(observats)),
    , drop = FALSE
  ]
  absencies$any <- any

  esperats <- nrow(graella)
  stopifnot(
    esperats == 9786L,
    nrow(absencies) == esperats - nrow(observats)
  )

  # Contrast: les mateixes combinacions figuren a l'edat simple?
  alt <- llegir_font(any, alternativa = TRUE)
  stopifnot(
    all(c(camps_territori, "SEXE", "EDAT_1") %in% names(alt)),
    !anyNA(alt[c(camps_territori, "SEXE", "EDAT_1")])
  )
  edat_simple <- suppressWarnings(as.integer(alt$EDAT_1))
  stopifnot(!anyNA(edat_simple), all(edat_simple %in% 0:101))
  alt$EDAT_Q <- ifelse(
    edat_simple == 101L, "21",
    as.character(pmin(edat_simple %/% 5L, 20L))
  )
  claus_alt <- unique(obtenir_clau(
    alt[alt$EDAT_Q %in% edats_q, , drop = FALSE]
  ))
  presents_alt <- sum(obtenir_clau(absencies) %in% claus_alt)

  # Classificació dels registres efectivament publicats a F001.
  es_numeric <- grepl("^[0-9]+$", f001$Valor)
  stopifnot(all(es_numeric | f001$Valor == ".."))
  nombres <- suppressWarnings(as.numeric(f001$Valor))
  estat <- ifelse(
    f001$Valor == "..", "Protegit",
    ifelse(nombres == 0, "Zero explícit", "Positiu")
  )
  codis_edat <- as.integer(f001$EDAT_Q)
  grup <- ifelse(codis_edat <= 17, "0-89",
                 ifelse(codis_edat == 18, "90-94",
                        ifelse(codis_edat == 19, "95-99",
                               ifelse(codis_edat == 20, "100+", "No consta"))))

  list(
    resum = data.frame(
      any = any,
      esperats = esperats,
      observats = nrow(observats),
      absents = nrow(absencies),
      pct_absents = round(100 * nrow(absencies) / esperats, 2),
      no_consta = sum(f001$EDAT_Q == "21")
    ),
    absencies = absencies,
    valors = data.frame(grup = grup, sexe = f001$SEXE, estat = estat),
    presents_alt = presents_alt
  )
}

resultats <- lapply(anys, analitzar_any)
completitud_f001 <- do.call(rbind, lapply(resultats, `[[`, "resum"))
absencies <- do.call(rbind, lapply(resultats, `[[`, "absencies"))
detall_valors <- do.call(rbind, lapply(resultats, `[[`, "valors"))
n_presents_alt <- sum(vapply(resultats, `[[`, integer(1), "presents_alt"))
rownames(completitud_f001) <- NULL
rownames(absencies) <- NULL

# 3. Controls de coherència i resultats de referència
n_absents <- nrow(absencies)
n_protegits <- sum(detall_valors$estat == "Protegit")
n_zeros <- sum(detall_valors$estat == "Zero explícit")
protegits_90 <- sum(
  detall_valors$estat == "Protegit" &
    detall_valors$grup %in% c("90-94", "95-99", "100+")
)
protegits_0_89 <- sum(
  detall_valors$estat == "Protegit" & detall_valors$grup == "0-89"
)
protegits_no_consta <- sum(
  detall_valors$estat == "Protegit" & detall_valors$grup == "No consta"
)

stopifnot(
  nrow(completitud_f001) == 11L,
  sum(completitud_f001$esperats) == 107646L,
  sum(completitud_f001$observats) == 105577L,
  n_absents == 2069L,
  sum(completitud_f001$no_consta) == 3L,
  n_presents_alt == 0L,
  all(absencies$EDAT_Q %in% c("18", "19", "20")),
  nrow(detall_valors) == 105580L,
  n_protegits == 4181L,
  n_zeros == 0L,
  protegits_90 == 4151L,
  protegits_0_89 == 27L,
  protegits_no_consta == 3L
)

cat("\nCOMPLETITUD F001 2015-2025\n")
print(completitud_f001, row.names = FALSE)
cat("\nABSÈNCIES PER EDAT I CODI DE SEXE (1=Dona; 2=Home)\n")
print(with(absencies, table(EDAT_Q, SEXE)))
cat("\nVALORS PROTEGITS PER GRUP I CODI DE SEXE\n")
print(with(subset(detall_valors, estat == "Protegit"), table(grup, sexe)))

# 4. Taules de resultats (es preserva l'esquema anterior)
absencies$sexe_descripcio <- ifelse(absencies$SEXE == "1", "Dona", "Home")
absencies <- absencies[
  order(absencies$any, absencies$Codi_Districte, absencies$Codi_Barri,
        absencies$AEB, absencies$SEXE, absencies$EDAT_Q),
  c("any", camps_territori, "SEXE", "EDAT_Q", "sexe_descripcio"),
  drop = FALSE
]
rownames(absencies) <- NULL

dir.create("resultats/taules", recursive = TRUE, showWarnings = FALSE)
dir.create("metadades", recursive = TRUE, showWarnings = FALSE)

ruta_anual <- "resultats/taules/DAT-02_06_completitud_F001_anual.csv"
ruta_absencies <- "resultats/taules/DAT-02_06_absencies_F001.csv"
ruta_notes <- "metadades/notes_completitud_F001.md"

write.csv(completitud_f001, ruta_anual, row.names = FALSE, fileEncoding = "UTF-8")
write.csv(absencies, ruta_absencies, row.names = FALSE, fileEncoding = "UTF-8")

# 5. Nota metodològica generada a partir dels resultats
notes <- c(
  "# DAT-02.6 - Completitud demogràfica F001",
  "",
  "## Fonts i abast",
  "",
  "- Open Data BCN: F001 (edat quinquennal) i F001-ALT (edat simple), 2015-2025.",
  "- Diccionari `pad_dimensions`: SEXE=1 Dona; SEXE=2 Home.",
  "- Graella teòrica anual: 233 AEB x 2 sexes x 21 grups d'edat (0-20).",
  "- EDAT_Q=21 (No consta) s'examina per separat.",
  "",
  "## Resultats",
  "",
  sprintf("- Combinacions potencials: %d.", sum(completitud_f001$esperats)),
  sprintf("- Combinacions observades: %d.", sum(completitud_f001$observats)),
  sprintf("- Combinacions absents: %d (%.2f%%).", n_absents,
          100 * n_absents / sum(completitud_f001$esperats)),
  sprintf("- Absències a 90-94: %d; 95-99: %d; 100+: %d.",
          sum(absencies$EDAT_Q == "18"), sum(absencies$EDAT_Q == "19"),
          sum(absencies$EDAT_Q == "20")),
  sprintf("- Combinacions absents també sense registre a F001-ALT: %d de %d.",
          n_absents - n_presents_alt, n_absents),
  sprintf("- Registres protegits (..): %d; zeros explícits: %d.",
          n_protegits, n_zeros),
  sprintf("- Protegits de 90 anys o més: %d; 0-89: %d; No consta: %d.",
          protegits_90, protegits_0_89, protegits_no_consta),
  "- Les xifres anteriors compten registres/combinacions, no persones.",
  "",
  "## Interpretació i decisions",
  "",
  "- La coincidència de les absències entre fonts no demostra que siguin zeros.",
  "- Les combinacions absents, els valors protegits i els zeros són situacions diferents.",
  "- No s'imputen zeros ni es recuperen valors protegits automàticament.",
  "- Les dades originals es conserven sense modificar.",
  "",
  "## Pendent",
  "",
  "- Confirmar documentalment el criteri oficial d'omissió de combinacions.",
  "- Definir el tractament de supressions i absències a les agregacions.",
  "- Avaluar la robustesa dels indicadors demogràfics."
)
writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)

# 6. Verificació final
stopifnot(
  all(file.exists(c(ruta_anual, ruta_absencies, ruta_notes))),
  nrow(read.csv(ruta_anual)) == 11L,
  nrow(read.csv(ruta_absencies)) == n_absents
)
cat("\nVALIDACIÓ FINAL DAT-02.6\n")
cat("Anualitats:", nrow(completitud_f001), "\n")
cat("Combinacions absents:", n_absents, "\n")
cat("Valors protegits:", n_protegits, "\n")
cat("Absències amb registre a F001-ALT:", n_presents_alt, "\n")
cat("Fitxers verificats: 3 de 3\n")
cat("Script completat correctament.\n")

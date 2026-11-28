# ==========================================
# DAT-02.2 - Control de qualitat de F010
# Font: Open Data BCN
# Periode: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F010"
ruta_registre <- "metadades/registre_procedencia_F010.csv"
noms <- paste0(anys, "_pad_cdo_b_barri-des.csv")
rutes <- file.path(carpeta, noms)
columnes_esperades <- c(
  "Any", "Codi_Barri", "Nom_Barri", "Valor", "CODI_BARRI_DEST"
)
claus <- c("Any", "Codi_Barri", "CODI_BARRI_DEST")
codis_barris <- as.character(1:73)

# 1. Verificar el registre de procedencia i els 11 originals
stopifnot(file.exists(ruta_registre), all(file.exists(rutes)))
registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "any", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("F010", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  all(grepl("^https://", registre$url)),
  identical(
    unname(as.character(tools::md5sum(rutes))),
    registre$md5
  )
)

# 2. Revisar anualment les claus i els valors publicats
comprovar_any <- function(any) {
  ruta <- file.path(carpeta, paste0(any, "_pad_cdo_b_barri-des.csv"))
  d <- read.csv(
    ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE
  )
  stopifnot(
    nrow(d) > 0L,
    length(names(d)) == length(columnes_esperades),
    setequal(names(d), columnes_esperades)
  )

  v <- trimws(d$Valor)
  numeric_valid <- !is.na(v) & grepl("^[0-9]+$", v)
  dos_punts <- !is.na(v) & v == ".."
  guio <- !is.na(v) & v == "-"
  buit <- is.na(v) | v == ""
  altres <- !(numeric_valid | dos_punts | guio | buit)
  claus_buides <- Reduce(`|`, lapply(
    d[claus], function(x) is.na(x) | trimws(x) == ""
  ))

  origen_valid <- d$Codi_Barri %in% codis_barris
  dest_valid <- d$CODI_BARRI_DEST %in% codis_barris
  codis_no_habituals <- !origen_valid | !dest_valid
  mateix_barri <- origen_valid & dest_valid &
    d$Codi_Barri == d$CODI_BARRI_DEST
  altres_barris <- origen_valid & dest_valid & !mateix_barri

  # Un mateix codi d'origen ha de tenir una denominacio estable cada any.
  parelles_nom <- unique(d[c("Codi_Barri", "Nom_Barri")])
  codis_amb_mes_un_nom <- sum(duplicated(parelles_nom$Codi_Barri))

  qualitat <- data.frame(
    any = any,
    registres = nrow(d),
    barris_origen = length(unique(d$Codi_Barri)),
    barris_destinacio = length(unique(d$CODI_BARRI_DEST)),
    barris_origen_1_73 = length(unique(d$Codi_Barri[origen_valid])),
    barris_destinacio_1_73 = length(unique(d$CODI_BARRI_DEST[dest_valid])),
    anys_correctes = identical(unique(d$Any), as.character(any)),
    ordre_columnes_diferent = !identical(names(d), columnes_esperades),
    numerics = sum(numeric_valid),
    dos_punts = sum(dos_punts),
    guions = sum(guio),
    zeros = sum(numeric_valid & v == "0"),
    buits = sum(buit),
    altres_no_numerics = sum(altres),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(d[claus])),
    codis_no_habituals = sum(codis_no_habituals),
    codis_amb_mes_un_nom = codis_amb_mes_un_nom,
    stringsAsFactors = FALSE
  )

  # Resum de les parelles origen-destinacio. No es pressuposa una
  # matriu completa de 73 x 73 ni s'assignen zeros als absents.
  grups <- list(
    "Dins del mateix barri" = mateix_barri,
    "Entre barris diferents" = altres_barris,
    "Codis fora de 1-73" = codis_no_habituals
  )
  moviments <- do.call(rbind, lapply(names(grups), function(nom) {
    i <- grups[[nom]]
    data.frame(
      any = any,
      tipus_moviment = nom,
      registres = sum(i),
      numerics = sum(numeric_valid & i),
      dos_punts = sum(dos_punts & i),
      guions = sum(guio & i),
      zeros = sum(numeric_valid & v == "0" & i),
      altres = sum((buit | altres) & i),
      stringsAsFactors = FALSE
    )
  }))

  # Guardar les categories de codi inesperades, sense eliminar-les.
  detalls <- list(
    origen = d$Codi_Barri[!origen_valid],
    destinacio = d$CODI_BARRI_DEST[!dest_valid]
  )
  especials <- do.call(rbind, lapply(names(detalls), function(camp) {
    valors <- detalls[[camp]]
    if (!length(valors)) return(NULL)
    t <- table(valors, useNA = "ifany")
    data.frame(
      any = any, camp = camp,
      codi = names(t), registres = as.integer(t),
      stringsAsFactors = FALSE
    )
  }))

  stopifnot(
    sum(qualitat$numerics, qualitat$dos_punts, qualitat$guions,
        qualitat$buits, qualitat$altres_no_numerics) == nrow(d),
    sum(moviments$registres) == nrow(d),
    sum(moviments$numerics) == sum(numeric_valid),
    sum(moviments$dos_punts) == sum(dos_punts),
    sum(moviments$guions) == sum(guio)
  )
  list(qualitat = qualitat, moviments = moviments, especials = especials,
       altres_simbols = sort(unique(v[altres])))
}

# 3. Agregar els resultats de totes les anualitats
resultats <- lapply(anys, comprovar_any)
qualitat_f010 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
moviments_f010 <- do.call(rbind, lapply(resultats, `[[`, "moviments"))
especials_f010 <- do.call(rbind, lapply(resultats, `[[`, "especials"))
altres_simbols_f010 <- sort(unique(unlist(
  lapply(resultats, `[[`, "altres_simbols"), use.names = FALSE
)))
rownames(qualitat_f010) <- NULL
rownames(moviments_f010) <- NULL
if (!is.null(especials_f010)) rownames(especials_f010) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F010 PER ANY\n")
print(qualitat_f010, row.names = FALSE)

cat("\nDISPONIBILITAT SEGONS TIPUS DE MOVIMENT F010\n")
resum_moviments <- aggregate(
  cbind(registres, numerics, dos_punts, guions, zeros, altres) ~
    tipus_moviment,
  data = moviments_f010, FUN = sum
)
print(resum_moviments, row.names = FALSE)

cat("\nCODIS FORA DE 1-73 F010\n")
if (is.null(especials_f010)) {
  cat("No s'han detectat codis fora de 1-73.\n")
} else {
  print(especials_f010, row.names = FALSE)
}

cat("\nALTRES SIMBOLS DE VALOR F010\n")
if (!length(altres_simbols_f010)) {
  cat("No s'han detectat altres simbols.\n")
} else {
  print(altres_simbols_f010)
}

# 4. Validar aspectes estructurals; les incidencies es documenten
stopifnot(
  identical(qualitat_f010$any, anys),
  all(qualitat_f010$anys_correctes),
  !any(qualitat_f010$ordre_columnes_diferent),
  all(qualitat_f010$claus_buides == 0L),
  all(qualitat_f010$claus_duplicades == 0L),
  all(qualitat_f010$buits == 0L)
)

cat("\nRESUM DE COMPROVACIONS F010\n")
cat("Registres analitzats:", sum(qualitat_f010$registres), "\n")
cat("Valors numerics:", sum(qualitat_f010$numerics), "\n")
cat("Simbol '..':", sum(qualitat_f010$dos_punts), "\n")
cat("Simbol '-':", sum(qualitat_f010$guions), "\n")
cat("Zeros publicats:", sum(qualitat_f010$zeros), "\n")
cat("Buits i altres:", sum(qualitat_f010$buits), "i",
    sum(qualitat_f010$altres_no_numerics), "\n")
cat("Claus duplicades:", sum(qualitat_f010$claus_duplicades), "\n")
cat("MD5 originals verificats:", length(anys), "de", length(anys), "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial completada; comprovacions finals i documentacio a continuacio.\n")

# 5. Validar la graella de 73 x 73 i distingir absencies de '..'
# Les combinacions absents no s'interpreten com a zeros.
stopifnot(
  all(qualitat_f010$barris_origen == 73L),
  all(qualitat_f010$barris_destinacio == 73L),
  all(qualitat_f010$barris_origen_1_73 == 73L),
  all(qualitat_f010$barris_destinacio_1_73 == 73L),
  all(qualitat_f010$codis_no_habituals == 0L),
  all(qualitat_f010$codis_amb_mes_un_nom == 0L),
  all(qualitat_f010$altres_no_numerics == 0L),
  all(qualitat_f010$guions == 0L),
  all(qualitat_f010$zeros == 0L),
  is.null(especials_f010),
  length(altres_simbols_f010) == 0L
)

tipus_analitzats <- c(
  "Dins del mateix barri", "Entre barris diferents"
)
combinacions_per_tipus <- c(73L, 73L * 72L)

disponibilitat <- do.call(rbind, lapply(anys, function(any) {
  m <- moviments_f010[
    moviments_f010$any == any &
      moviments_f010$tipus_moviment %in% tipus_analitzats,
    , drop = FALSE
  ]
  m <- m[match(tipus_analitzats, m$tipus_moviment), , drop = FALSE]
  stopifnot(nrow(m) == 2L, !anyNA(m$tipus_moviment))

  m$combinacions_esperades <- combinacions_per_tipus
  m$absents <- m$combinacions_esperades - m$registres
  m$pct_cobertura <- round(
    100 * m$registres / m$combinacions_esperades, 2
  )
  m$pct_dos_punts_sobre_publicats <- round(
    100 * m$dos_punts / m$registres, 2
  )
  m[c(
    "any", "tipus_moviment", "combinacions_esperades",
    "registres", "numerics", "dos_punts", "guions",
    "zeros", "altres", "absents", "pct_cobertura",
    "pct_dos_punts_sobre_publicats"
  )]
}))
rownames(disponibilitat) <- NULL

control_qualitat <- qualitat_f010
control_qualitat$combinacions_esperades <- 73L * 73L
control_qualitat$combinacions_absents <-
  control_qualitat$combinacions_esperades - control_qualitat$registres
control_qualitat$pct_cobertura <- round(
  100 * control_qualitat$registres /
    control_qualitat$combinacions_esperades, 2
)

diagonal <- disponibilitat[
  disponibilitat$tipus_moviment == "Dins del mateix barri",
  , drop = FALSE
]
entre <- disponibilitat[
  disponibilitat$tipus_moviment == "Entre barris diferents",
  , drop = FALSE
]

stopifnot(
  nrow(control_qualitat) == 11L,
  nrow(disponibilitat) == 22L,
  nrow(diagonal) == 11L,
  nrow(entre) == 11L,
  all(control_qualitat$combinacions_absents >= 0L),
  all(disponibilitat$absents >= 0L),
  all(diagonal$registres == 73L),
  all(diagonal$absents == 0L),
  identical(control_qualitat$combinacions_absents,
            as.integer(entre$absents)),
  all(disponibilitat$numerics + disponibilitat$dos_punts +
        disponibilitat$guions + disponibilitat$zeros +
        disponibilitat$altres == disponibilitat$registres),
  sum(control_qualitat$registres) == 47815L,
  sum(control_qualitat$numerics) == 31041L,
  sum(control_qualitat$dos_punts) == 16774L,
  sum(control_qualitat$combinacions_absents) == 10804L,
  sum(diagonal$registres) == 803L,
  sum(diagonal$numerics) == 796L,
  sum(diagonal$dos_punts) == 7L,
  sum(entre$registres) == 47012L,
  sum(entre$numerics) == 30245L,
  sum(entre$dos_punts) == 16767L,
  sum(entre$absents) == 10804L,
  sum(disponibilitat$combinacions_esperades) == 73L * 73L * 11L,
  sum(disponibilitat$registres) == sum(control_qualitat$registres)
)

cat("\nCOMPLETITUD DE LA MATRIU F010 PER ANY\n")
print(
  control_qualitat[c(
    "any", "registres", "numerics", "dos_punts",
    "combinacions_esperades", "combinacions_absents", "pct_cobertura"
  )], row.names = FALSE
)

cat("\nCOMPLETITUD SEGONS TIPUS DE MOVIMENT F010\n")
resum_disponibilitat <- aggregate(
  cbind(combinacions_esperades, registres, numerics,
        dos_punts, absents) ~ tipus_moviment,
  data = disponibilitat, FUN = sum
)
print(resum_disponibilitat, row.names = FALSE)

# 6. Notes metodologiques de l'auditoria inicial
notes <- c(
  "# F010 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Origen i abast",
  "- Font: Ajuntament de Barcelona, Open Data BCN.",
  "- Conjunt: `pad_cdo_b_barri-des` (canvis de domicili per barri d'origen i destinacio).",
  "- URL: https://opendata-ajuntament.barcelona.cat/data/ca/dataset/pad_cdo_b_barri-des",
  "- Anualitats: 2015-2025, 11 CSV originals conservats a `dades/originals/F010/`.",
  "- Variables: `Any`, `Codi_Barri` (origen), `Nom_Barri`, `Valor` i `CODI_BARRI_DEST` (destinacio).",
  "- Els 73 codis de barri (1-73) apareixen cada any tant a origen com a destinacio.",
  "- Els 11 MD5 originals estan verificats al registre de procedencia.",
  "",
  "## Integritat i completitud (2015-2025)",
  "- Graella potencial: 58.619 combinacions = 73 origens x 73 destinacions x 11 anys.",
  "- Registres publicats: 47.815, dels quals 31.041 numerics i 16.774 amb `..`.",
  "- Combinacions absents de la graella potencial: 10.804, totes entre barris diferents.",
  "- Moviments dins del mateix barri: 803 registres publicats (796 numerics; 7 amb `..`); cap combinacio diagonal absent.",
  "- Moviments entre barris diferents: 47.012 registres publicats (30.245 numerics; 16.767 amb `..`); 10.804 combinacions absents.",
  "- No hi ha guions, zeros publicats, buits, altres simbols, claus buides ni duplicades.",
  "- Tampoc no hi ha codis fora de 1-73 ni codis d'origen amb mes d'un nom dins d'un mateix any.",
  "- Les combinacions absents no equivalen automaticament a zero; no s'han imputat valors.",
  "- El simbol `..` s'ha conservat sense assignar-li cap valor numeric.",
  "",
  "## Limitacions i decisions pendents",
  "- Separar la diagonal (canvis dins d'un mateix barri) dels fluxos entre barris diferents.",
  "- L'existencia de registres per tots els barris no demostra l'estabilitat de la delimitacio territorial; comprovar-la a DAT-04.",
  "- Abans de sumar fluxos o calcular taxes, determinar el tractament de les combinacions absents i de `..` (DAT-03).",
  "- No confondre nombre de canvis de domicili amb persones uniques ni inferir directament desplacament per gentrificacio.",
  "- Comprovar la comparabilitat de F010 amb F008 i F009 abans de contrastar fluxos entre escales.",
  "- Els indicadors definitius de fluxos i la seva interpretacio corresponen a IND-01 i ANA.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F010.csv`: qualitat i completitud per any.",
  "- `metadades/disponibilitat_categories_F010.csv`: disponibilitat per any i tipus de moviment.",
  "- `metadades/registre_procedencia_F010.csv`: URLs i empremtes MD5 dels 11 CSV originals.",
  "- Els originals i el registre de procedencia no es modifiquen."
)

# 7. Escriure metadades sense sobreescriptures silencioses
carpeta_metadades <- "metadades"
dir.create(carpeta_metadades, recursive = TRUE, showWarnings = FALSE)

escriu_si_no_existeix_o_coincideix <- function(ruta, crea_temporal) {
  provisional <- tempfile(pattern = "F010_documentacio_")
  on.exit(unlink(provisional), add = TRUE)
  crea_temporal(provisional)
  stopifnot(file.exists(provisional), file.info(provisional)$size > 0L)

  if (file.exists(ruta)) {
    stopifnot(identical(
      unname(as.character(tools::md5sum(provisional))),
      unname(as.character(tools::md5sum(ruta)))
    ))
  } else {
    stopifnot(file.copy(provisional, ruta))
  }
  invisible(ruta)
}

ruta_control <- file.path(carpeta_metadades, "control_qualitat_F010.csv")
ruta_disponibilitat <- file.path(
  carpeta_metadades, "disponibilitat_categories_F010.csv"
)
ruta_notes <- file.path(carpeta_metadades, "notes_qualitat_F010.md")

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  write.csv(control_qualitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  write.csv(disponibilitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nRESUM DE COMPROVACIONS F010 - DEFINITIU\n")
cat("Registres analitzats:", sum(control_qualitat$registres), "\n")
cat("Valors numerics:", sum(control_qualitat$numerics), "\n")
cat("Simbol '..':", sum(control_qualitat$dos_punts), "\n")
cat("Combinacions absents:", sum(control_qualitat$combinacions_absents), "\n")
cat("Absents entre barris diferents:", sum(entre$absents), "\n")
cat("Claus duplicades:", sum(control_qualitat$claus_duplicades), "\n")
cat("MD5 originals verificats:", length(anys), "de", length(anys), "\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat valors.\n")

cat("\nDOCUMENTACIO F010\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

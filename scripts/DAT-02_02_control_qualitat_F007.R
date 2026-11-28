# ==========================================
# DAT-02.2 - Control de qualitat de F007
# Font: Portal de Dades de Barcelona (exportacio ZIP manual)
# Periode del TFM: 2015-2025
# ==========================================

carpeta <- "dades/originals/F007"
ruta_registre <- "metadades/registre_procedencia_F007.csv"
anys_tfm <- 2015:2025
nacionalitats_esperades <- c(
  "Espanya", "Resta de la Unió Europea", "Resta del món", "No consta"
)

# 1. Verificar la procedencia del ZIP i els dos fitxers interns
stopifnot(dir.exists(carpeta), file.exists(ruta_registre))
fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)
stopifnot(length(fitxers_zip) == 1L)
ruta_zip <- fitxers_zip[[1]]

registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  nrow(registre) == 1L,
  identical(registre$id_font, "F007"),
  identical(registre$ruta_local, ruta_zip),
  identical(registre$fitxer, basename(ruta_zip)),
  identical(registre$md5,
            unname(as.character(tools::md5sum(ruta_zip)))),
  identical(registre$fitxer_csv_intern, "Taula estadistica.csv"),
  identical(registre$fitxer_metadades_intern, "Metadata.txt"),
  grepl("ztp8tiks8r", registre$url, fixed = TRUE),
  grepl("emigrants", registre$titol, ignore.case = TRUE)
)

llegeix_originals <- function(ruta) {
  temporal <- tempfile(pattern = "F007_qualitat_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)

  membres <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(setequal(membres, c("Metadata.txt", "Taula estadistica.csv")))
  utils::unzip(ruta, exdir = temporal)

  csv <- file.path(temporal, "Taula estadistica.csv")
  txt <- file.path(temporal, "Metadata.txt")
  stopifnot(
    file.exists(csv), file.exists(txt),
    identical(registre$md5_csv,
              unname(as.character(tools::md5sum(csv)))),
    identical(registre$md5_metadades,
              unname(as.character(tools::md5sum(txt))))
  )

  # El CSV exportat utilitza la codificacio Latin-1 i el separador ';'.
  linies <- readLines(csv, warn = FALSE, encoding = "latin1")
  Encoding(linies) <- "latin1"
  enc2utf8(linies)
}

linies <- llegeix_originals(ruta_zip)
camps <- strsplit(linies, ";", fixed = TRUE)
stopifnot(length(camps) >= 3L)

# 2. Validar les dues capcaleres i les 132 files originals
cap_anys <- camps[[1]]
cap_nacionalitats <- camps[[2]]
files <- camps[-c(1L, 2L)]
anys_originals <- suppressWarnings(as.integer(cap_anys[-(1:3)]))
n_nacionalitats <- length(nacionalitats_esperades)
n_columnes <- 3L + length(anys_originals) * n_nacionalitats

stopifnot(
  identical(cap_anys[c(1, 3)], c("Territori", "Sexe")),
  identical(cap_nacionalitats[1:3], cap_anys[1:3]),
  identical(anys_originals, 1997:2025),
  all(anys_tfm %in% anys_originals),
  length(cap_nacionalitats) == n_columnes,
  all(lengths(files) == n_columnes),
  length(files) == 132L
)

for (i in seq_along(anys_originals)) {
  posicions <- 3L + n_nacionalitats * (i - 1L) +
    seq_len(n_nacionalitats)
  stopifnot(identical(cap_nacionalitats[posicions],
                      nacionalitats_esperades))
}

# 3. Identificar les dimensions; no barrejar ciutat i districtes
extreu_columna <- function(posicio) {
  vapply(files, function(x) x[[posicio]], character(1))
}
neteja_etiqueta <- function(x) {
  trimws(gsub("\u00a0", " ", x, fixed = TRUE))
}

claus <- data.frame(
  territori = neteja_etiqueta(extreu_columna(1L)),
  titulacio = neteja_etiqueta(extreu_columna(2L)),
  sexe = neteja_etiqueta(extreu_columna(3L)),
  stringsAsFactors = FALSE
)
territoris <- unique(claus$territori)
titulacions <- unique(claus$titulacio)
sexes <- unique(claus$sexe)

stopifnot(
  !anyNA(claus),
  all(nzchar(claus$territori)),
  all(nzchar(claus$titulacio)),
  all(nzchar(claus$sexe)),
  sum(duplicated(claus)) == 0L,
  nrow(claus) == 11L * 6L * 2L,
  length(territoris) == 11L,
  "Barcelona" %in% territoris,
  length(titulacions) == 6L,
  setequal(sexes, c("Dona", "Home")),
  all(table(claus$territori) == 12L),
  all(table(claus$titulacio) == 22L),
  all(table(claus$sexe) == 66L)
)

# 4. Convertir NOMES a memoria les cel.les de 2015-2025 a format llarg
# Cada bloc anual te quatre columnes, una per nacionalitat.
llarg <- do.call(rbind, lapply(anys_tfm, function(any) {
  i <- match(any, anys_originals)
  posicions <- 3L + n_nacionalitats * (i - 1L) +
    seq_len(n_nacionalitats)
  do.call(rbind, lapply(seq_along(posicions), function(j) {
    data.frame(
      any = any,
      territori = claus$territori,
      titulacio = claus$titulacio,
      sexe = claus$sexe,
      nacionalitat = nacionalitats_esperades[[j]],
      valor_original = extreu_columna(posicions[[j]]),
      stringsAsFactors = FALSE
    )
  }))
}))
rownames(llarg) <- NULL

stopifnot(
  nrow(llarg) == 11L * 11L * 6L * 2L * 4L,
  !anyDuplicated(llarg[c(
    "any", "territori", "titulacio", "sexe", "nacionalitat"
  )])
)

# 5. Classificar els valors sense interpretar '-' ni '..'
v <- trimws(llarg$valor_original)
es_numeric <- !is.na(v) & grepl("^[0-9]+$", v)
es_dospunts <- !is.na(v) & v == ".."
es_guio <- !is.na(v) & v == "-"
es_buit <- is.na(v) | v == ""
es_altre <- !(es_numeric | es_dospunts | es_guio | es_buit)

llarg$tipus_valor <- ifelse(
  es_numeric, "numeric",
  ifelse(es_dospunts, "..",
         ifelse(es_guio, "-", ifelse(es_buit, "buit", "altre")))
)

resum_grup <- function(variable) {
  nivells <- unique(llarg[[variable]])
  recompte <- table(
    factor(llarg[[variable]], levels = nivells),
    factor(llarg$tipus_valor,
           levels = c("numeric", "..", "-", "buit", "altre"))
  )
  data.frame(
    grup = nivells,
    numerics = as.integer(recompte[, "numeric"]),
    dos_punts = as.integer(recompte[, ".."]),
    guions = as.integer(recompte[, "-"]),
    buits = as.integer(recompte[, "buit"]),
    altres = as.integer(recompte[, "altre"]),
    stringsAsFactors = FALSE
  )
}

resum_any <- resum_grup("any")
names(resum_any)[1] <- "any"
resum_nacionalitat <- resum_grup("nacionalitat")
names(resum_nacionalitat)[1] <- "nacionalitat"
resum_titulacio <- resum_grup("titulacio")
names(resum_titulacio)[1] <- "titulacio"
resum_territori <- resum_grup("territori")
names(resum_territori)[1] <- "territori"

cat("\nDAT-02.2 - ESTRUCTURA F007\n")
cat("Anys originals:", min(anys_originals), "-", max(anys_originals), "\n")
cat("Anys TFM:", min(anys_tfm), "-", max(anys_tfm), "\n")
cat("Files territorials/formatives:", nrow(claus), "\n")
cat("Territoris:", length(territoris), "(Barcelona + 10 districtes)\n")
cat("Titulacions:", length(titulacions), "\n")
cat("Sexes:", paste(sexes, collapse = ", "), "\n")
cat("Nacionalitats:", paste(nacionalitats_esperades, collapse = "; "), "\n")
cat("Registres en format llarg (2015-2025):", nrow(llarg), "\n")
cat("\nTITULACIONS ORIGINALS (espais normalitzats per llegibilitat)\n")
print(titulacions)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F007 PER ANY\n")
print(resum_any, row.names = FALSE)
cat("\nDISPONIBILITAT PER NACIONALITAT F007\n")
print(resum_nacionalitat, row.names = FALSE)
cat("\nDISPONIBILITAT PER TITULACIO F007\n")
print(resum_titulacio, row.names = FALSE)
cat("\nDISPONIBILITAT PER TERRITORI F007\n")
print(resum_territori, row.names = FALSE)

# 6. Controls finals: comptatges, claus i integritat; cap imputacio
stopifnot(
  all(rowSums(resum_any[-1L]) == nrow(claus) * 4L),
  sum(resum_any$numerics) == sum(es_numeric),
  sum(resum_any$dos_punts) == sum(es_dospunts),
  sum(resum_any$guions) == sum(es_guio),
  sum(resum_any$buits) == sum(es_buit),
  sum(resum_any$altres) == sum(es_altre),
  sum(unlist(resum_any[-1L])) == nrow(llarg),
  sum(es_buit) == 0L,
  sum(es_altre) == 0L
)

cat("\nRESUM DE COMPROVACIONS F007\n")
cat("Cel.les analitzades (2015-2025):", nrow(llarg), "\n")
cat("Valors numerics:", sum(es_numeric), "\n")
cat("Simbol '..':", sum(es_dospunts), "\n")
cat("Simbol '-':", sum(es_guio), "\n")
cat("Valors zero publicats:", sum(v == "0", na.rm = TRUE), "\n")
cat("Buits i altres simbols:", sum(es_buit), "i", sum(es_altre), "\n")
cat("Claus duplicades:", sum(duplicated(llarg[c(
  "any", "territori", "titulacio", "sexe", "nacionalitat"
)])), "\n")
cat("MD5 verificats: ZIP, CSV intern i metadades\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial completada; comprovacions finals i documentacio a continuacio.\n")

# 7. Comprovacions finals especifiques de la serie exportada
# El nombre de cel.les per any ha de ser constant (132 files x 4 nacionalitats).
stopifnot(
  nrow(llarg) == 5808L,
  sum(es_numeric) == 3436L,
  sum(es_dospunts) == 623L,
  sum(es_guio) == 1749L,
  all(rowSums(resum_any[-1L]) == 528L),
  sum(rowSums(resum_nacionalitat[-1L])) == nrow(llarg),
  sum(rowSums(resum_titulacio[-1L])) == nrow(llarg),
  sum(rowSums(resum_territori[-1L])) == nrow(llarg)
)

# No consta es una categoria de la dimensio; no s'ha de confondre amb '-'.
no_consta_nac <- resum_nacionalitat[
  resum_nacionalitat$nacionalitat == "No consta", , drop = FALSE
]
no_consta_tit <- resum_titulacio[
  resum_titulacio$titulacio == "No consta", , drop = FALSE
]
stopifnot(nrow(no_consta_nac) == 1L, nrow(no_consta_tit) == 1L)

cat("\nDISTRIBUCIO DELS SIMBOLS EN CATEGORIES 'NO CONSTA' F007\n")
print(no_consta_nac, row.names = FALSE)
print(no_consta_tit, row.names = FALSE)

# 8. Preparar taules reproduibles de qualitat i disponibilitat
control_qualitat <- resum_any
control_qualitat$cel_les_esperades <- 528L
control_qualitat$pct_numerics <- round(
  100 * control_qualitat$numerics / control_qualitat$cel_les_esperades, 2
)
control_qualitat$pct_dos_punts <- round(
  100 * control_qualitat$dos_punts / control_qualitat$cel_les_esperades, 2
)
control_qualitat$pct_guions <- round(
  100 * control_qualitat$guions / control_qualitat$cel_les_esperades, 2
)

crea_disponibilitat <- function(taula, dimensio) {
  stopifnot(ncol(taula) == 6L)
  data.frame(
    dimensio = dimensio,
    categoria = as.character(taula[[1L]]),
    cel_les_esperades = rowSums(taula[-1L]),
    numerics = taula$numerics,
    dos_punts = taula$dos_punts,
    guions = taula$guions,
    buits = taula$buits,
    altres = taula$altres,
    pct_numerics = round(
      100 * taula$numerics / rowSums(taula[-1L]), 2
    ),
    stringsAsFactors = FALSE
  )
}

disponibilitat <- rbind(
  crea_disponibilitat(resum_nacionalitat, "nacionalitat"),
  crea_disponibilitat(resum_titulacio, "titulacio"),
  crea_disponibilitat(resum_territori, "territori")
)
stopifnot(
  nrow(control_qualitat) == 11L,
  nrow(disponibilitat) == 4L + 6L + 11L,
  all(disponibilitat$cel_les_esperades > 0L)
)

# 9. Notes metodologiques: no atribuir significat als simbols sense font.
notes <- c(
  "# F007 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Origen i abast",
  "- Font: Ajuntament de Barcelona, Portal de Dades de Barcelona.",
  "- Taula: Persones emigrants per titulació acadèmica, nacionalitat i sexe.",
  "- Exportació manual: un ZIP amb `Taula estadistica.csv` i `Metadata.txt`.",
  "- Exportació original: 1997-2025; estudi: 2015-2025.",
  "- Unitat: nombre de persones. Territoris: Barcelona (total de ciutat) i 10 districtes.",
  "- Dimensions: 6 titulacions, 2 sexes, 4 nacionalitats i 11 anys del TFM.",
  "- CSV original: Latin-1, separador punt i coma, dues files de capçalera.",
  "- Original ZIP i MD5 dels dos fitxers interns verificats en el registre de procedència.",
  "",
  "## Integritat i disponibilitat (2015-2025)",
  "- 5.808 cel·les de la graella 11 anys × 11 territoris × 6 titulacions × 2 sexes × 4 nacionalitats.",
  "- Valors numèrics: 3.436; símbol `..`: 623; símbol `-`: 1.749.",
  "- Zero valors numèrics publicats com a 0; zero buits i altres símbols; zero claus duplicades.",
  "- No hi ha combinacions absents a la graella exportada: totes les cel·les existeixen.",
  "- L'absència de xifra numèrica en una cel·la no equival a una combinació absent.",
  "- Les categories 'No consta' de nacionalitat i titulació són categories explícites, diferents del símbol `-`.",
  "- El símbol `-` és especialment freqüent a la nacionalitat 'No consta' i a la titulació 'Sense estudis'.",
  "",
  "## Limitacions i decisions pendents",
  "- El fitxer `Metadata.txt` no documenta el significat de `..` ni de `-`.",
  "- Cal confirmar-ne la semàntica amb la documentació oficial del Portal de Dades; provisionalment es conserven diferenciats.",
  "- No transformar `-` o `..` en zero ni imputar-los sense justificació.",
  "- No sumar el total Barcelona i els deu districtes: són nivells territorials diferents.",
  "- Comparabilitat temporal de les categories de nacionalitat, especialment UE, pendent de verificar.",
  "- Escala mínima disponible en aquesta exportació: districte; no permet atribució directa als barris.",
  "- Aquesta auditoria no valida encara la comparabilitat longitudinal ni defineix indicadors D5.",
  "- Fonts, categories, cobertura i límits d'ús es revisaran a DAT-03, DAT-04 i IND-01.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F007.csv`: disponibilitat i símbols per any.",
  "- `metadades/disponibilitat_categories_F007.csv`: disponibilitat per nacionalitat, titulació i territori.",
  "- `metadades/registre_procedencia_F007.csv`: original i empremtes de control.",
  "- No s'han modificat els originals, no s'han imputat dades ni s'ha reescrit el registre de procedència."
)

# 10. Documentar sense sobreescriptures silencioses
carpeta_metadades <- "metadades"
dir.create(carpeta_metadades, recursive = TRUE, showWarnings = FALSE)

escriu_si_no_existeix_o_coincideix <- function(ruta, crear_temporal) {
  provisional <- tempfile(pattern = "F007_documentacio_")
  on.exit(unlink(provisional), add = TRUE)
  crear_temporal(provisional)
  stopifnot(file.exists(provisional), file.info(provisional)$size > 0)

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

ruta_control <- file.path(carpeta_metadades, "control_qualitat_F007.csv")
ruta_disponibilitat <- file.path(
  carpeta_metadades, "disponibilitat_categories_F007.csv"
)
ruta_notes <- file.path(carpeta_metadades, "notes_qualitat_F007.md")

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  write.csv(control_qualitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  write.csv(disponibilitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nRESUM DE COMPROVACIONS F007 - DEFINITIU\n")
cat("Cel.les analitzades (2015-2025):", nrow(llarg), "\n")
cat("Valors numerics:", sum(es_numeric), "\n")
cat("Simbol '..':", sum(es_dospunts), "\n")
cat("Simbol '-':", sum(es_guio), "\n")
cat("Buits i altres simbols:", sum(es_buit), "i", sum(es_altre), "\n")
cat("Claus duplicades: 0\n")
cat("MD5 verificats: ZIP, CSV intern i metadades\n")
cat("Registre de procedencia modificat: NO\n")
cat("Significat de '..' i '-': pendent de confirmacio oficial\n")
cat("No s'han imputat valors.\n")

cat("\nDOCUMENTACIO F007\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

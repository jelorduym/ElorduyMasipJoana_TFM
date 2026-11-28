# ==========================================
# DAT-02.2 - Control de qualitat de F009
# Font: Portal Barcelona Dades (exportacio ZIP manual)
# Periode del TFM: 2015-2025
# ==========================================

carpeta <- "dades/originals/F009"
ruta_registre <- "metadades/registre_procedencia_F009.csv"
anys_tfm <- 2015:2025
id_taula <- "6i4tcqgth5"

# 1. Comprovar els originals i el registre de procedencia
stopifnot(dir.exists(carpeta), file.exists(ruta_registre))
fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)
stopifnot(length(fitxers_zip) == 1L)
ruta_zip <- fitxers_zip[[1L]]

registre <- read.csv(
  ruta_registre, colClasses = "character",
  fileEncoding = "UTF-8-BOM", check.names = FALSE
)
stopifnot(
  nrow(registre) == 1L,
  identical(registre$id_font, "F009"),
  identical(registre$ruta_local, ruta_zip),
  identical(registre$fitxer, basename(ruta_zip)),
  identical(registre$md5,
            unname(as.character(tools::md5sum(ruta_zip)))),
  identical(registre$fitxer_csv_intern, "Taula estadistica.csv"),
  identical(registre$fitxer_metadades_intern, "Metadata.txt"),
  grepl(id_taula, registre$url, fixed = TRUE),
  grepl("Canvis de domicili", registre$titol, fixed = TRUE)
)

# 2. Extreure nomes temporalment els fitxers del ZIP i verificar-ne els MD5
llegeix_original <- function(ruta) {
  temporal <- tempfile(pattern = "F009_qualitat_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)

  membres <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(
    length(membres) == 2L,
    setequal(membres, c("Metadata.txt", "Taula estadistica.csv"))
  )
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

  # L'exportacio CSV fa servir Windows-1252 (apostrof tipografic).
  # Convertir les etiquetes a UTF-8 nomes en memoria.
  linies_bytes <- readLines(csv, warn = FALSE, encoding = "bytes")
  linies <- iconv(linies_bytes, from = "CP1252", to = "UTF-8",
                  sub = NA_character_)
  stopifnot(!anyNA(linies))
  linies
}

linies <- llegeix_original(ruta_zip)
camps <- strsplit(linies, ";", fixed = TRUE)
stopifnot(length(camps) >= 3L)

# 3. Comprovar les dues capcaleres i les 100 parelles de districtes
cap_anys <- camps[[1L]]
cap_sexes <- camps[[2L]]
files <- camps[-c(1L, 2L)]
anys_originals <- suppressWarnings(as.integer(cap_anys[-c(1L, 2L)]))
n_sexes <- 2L
n_columnes <- 2L + length(anys_originals) * n_sexes

neteja_etiqueta <- function(x) {
  trimws(gsub("\u00a0", " ", x, fixed = TRUE))
}

sexes <- neteja_etiqueta(cap_sexes[3:4])
stopifnot(
  length(cap_anys) == 31L,
  identical(cap_anys[[1L]], "Territori"),
  grepl("^Districte d", cap_anys[[2L]]),
  identical(cap_anys[1:2], cap_sexes[1:2]),
  identical(anys_originals, 1997:2025),
  all(anys_tfm %in% anys_originals),
  length(cap_sexes) == n_columnes,
  length(files) == 100L,
  all(lengths(files) == n_columnes),
  length(unique(sexes)) == n_sexes,
  identical(sexes, c("Dona", "Home")),
  all(nzchar(sexes))
)

for (i in seq_along(anys_originals)) {
  posicions <- 2L + n_sexes * (i - 1L) +
    seq_len(n_sexes)
  stopifnot(identical(neteja_etiqueta(cap_sexes[posicions]),
                      sexes))
}

extreu_columna <- function(posicio) {
  vapply(files, function(x) x[[posicio]], character(1))
}

claus <- data.frame(
  districte_baixa = neteja_etiqueta(extreu_columna(1L)),
  districte_alta = neteja_etiqueta(extreu_columna(2L)),
  stringsAsFactors = FALSE
)

# Identificar el districte pel nom, sense els sufixos '(Districte...)'.
# Nomes per comprovar si el moviment es dins del mateix districte.
nom_districte <- function(x) {
  trimws(sub(" [(]Districte.*$", "", x))
}
claus$baixa_nom <- nom_districte(claus$districte_baixa)
claus$alta_nom <- nom_districte(claus$districte_alta)
districtes_baixa <- unique(claus$baixa_nom)
districtes_alta <- unique(claus$alta_nom)

stopifnot(
  !anyNA(claus),
  all(nzchar(claus$districte_baixa)),
  all(nzchar(claus$districte_alta)),
  length(districtes_baixa) == 10L,
  length(districtes_alta) == 10L,
  setequal(districtes_baixa, districtes_alta),
  nrow(claus) == 10L * 10L,
  !anyDuplicated(claus[c("districte_baixa", "districte_alta")]),
  all(table(claus$baixa_nom) == 10L),
  all(table(claus$alta_nom) == 10L),
  sum(claus$baixa_nom == claus$alta_nom) == 10L
)

# 4. Construir nomes en memoria el format llarg del periode 2015-2025
llarg <- do.call(rbind, lapply(anys_tfm, function(any) {
  i <- match(any, anys_originals)
  posicions <- 2L + n_sexes * (i - 1L) +
    seq_len(n_sexes)
  do.call(rbind, lapply(seq_along(posicions), function(j) {
    data.frame(
      any = any,
      districte_baixa = claus$baixa_nom,
      districte_alta = claus$alta_nom,
      sexe = sexes[[j]],
      valor_original = extreu_columna(posicions[[j]]),
      stringsAsFactors = FALSE
    )
  }))
}))
rownames(llarg) <- NULL

stopifnot(
  nrow(llarg) == 11L * 10L * 10L * 2L,
  !anyDuplicated(llarg[c(
    "any", "districte_baixa", "districte_alta", "sexe"
  )])
)

llarg$tipus_moviment <- ifelse(
  llarg$districte_baixa == llarg$districte_alta,
  "Dins del mateix districte", "Entre districtes"
)

# 5. Classificar els simbols tal com estan publicats, sense imputar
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
names(resum_any)[1L] <- "any"
resum_sexe <- resum_grup("sexe")
names(resum_sexe)[1L] <- "sexe"
resum_baixa <- resum_grup("districte_baixa")
names(resum_baixa)[1L] <- "districte_baixa"
resum_alta <- resum_grup("districte_alta")
names(resum_alta)[1L] <- "districte_alta"
resum_moviment <- resum_grup("tipus_moviment")
names(resum_moviment)[1L] <- "tipus_moviment"

cat("\nDAT-02.2 - ESTRUCTURA F009\n")
cat("Anys originals:", min(anys_originals), "-", max(anys_originals), "\n")
cat("Anys TFM:", min(anys_tfm), "-", max(anys_tfm), "\n")
cat("Districtes de baixa:", length(districtes_baixa), "\n")
cat("Districtes d'alta:", length(districtes_alta), "\n")
cat("Parelles origen-destinacio:", nrow(claus), "\n")
cat("Parelles dins del mateix districte:",
    sum(claus$baixa_nom == claus$alta_nom), "\n")
cat("Sexes:", length(sexes), "\n")
cat("Cel.les 2015-2025:", nrow(llarg), "\n")
cat("\nCATEGORIES DE SEXE ORIGINALS (etiquetes llegibles)\n")
print(sexes)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F009 PER ANY\n")
print(resum_any, row.names = FALSE)
cat("\nDISPONIBILITAT PER SEXE F009\n")
print(resum_sexe, row.names = FALSE)
cat("\nDISPONIBILITAT PER DISTRICTE DE BAIXA F009\n")
print(resum_baixa, row.names = FALSE)
cat("\nDISPONIBILITAT PER DISTRICTE D'ALTA F009\n")
print(resum_alta, row.names = FALSE)
cat("\nDISPONIBILITAT SEGONS TIPUS DE MOVIMENT F009\n")
print(resum_moviment, row.names = FALSE)

# 6. Controls finals; els originals i el registre no es modifiquen
stopifnot(
  all(rowSums(resum_any[-1L]) == 200L),
  nrow(llarg) == 2200L,
  sum(llarg$tipus_moviment == "Dins del mateix districte") == 220L,
  sum(llarg$tipus_moviment == "Entre districtes") == 1980L,
  sum(resum_any$numerics) == sum(es_numeric),
  sum(resum_any$dos_punts) == sum(es_dospunts),
  sum(resum_any$guions) == sum(es_guio),
  sum(resum_any$buits) == sum(es_buit),
  sum(resum_any$altres) == sum(es_altre),
  sum(unlist(resum_any[-1L])) == nrow(llarg),
  sum(es_buit) == 0L,
  sum(es_altre) == 0L,
  sum(resum_moviment$numerics + resum_moviment$dos_punts +
        resum_moviment$guions) == nrow(llarg)
)

cat("\nRESUM DE COMPROVACIONS F009\n")
cat("Cel.les analitzades (2015-2025):", nrow(llarg), "\n")
cat("Valors numerics:", sum(es_numeric), "\n")
cat("Simbol '..':", sum(es_dospunts), "\n")
cat("Simbol '-':", sum(es_guio), "\n")
cat("Valors zero publicats:", sum(v == "0", na.rm = TRUE), "\n")
cat("Buits i altres simbols:", sum(es_buit), "i", sum(es_altre), "\n")
cat("Claus duplicades:", sum(duplicated(llarg[c(
  "any", "districte_baixa", "districte_alta", "sexe"
)])), "\n")
cat("MD5 verificats: ZIP, CSV intern i metadades\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial completada; comprovacions finals i documentacio a continuacio.\n")


# 7. Comprovacions finals de la graella i de la completitud
# Cada any: 10 districtes de baixa x 10 d'alta x 2 sexes.
stopifnot(
  nrow(llarg) == 2200L,
  sum(es_numeric) == 2200L,
  sum(es_dospunts) == 0L,
  sum(es_guio) == 0L,
  sum(es_buit) == 0L,
  sum(es_altre) == 0L,
  sum(v == "0", na.rm = TRUE) == 0L,
  all(rowSums(resum_any[-1L]) == 200L),
  all(rowSums(resum_sexe[-1L]) == 1100L),
  all(rowSums(resum_baixa[-1L]) == 220L),
  all(rowSums(resum_alta[-1L]) == 220L),
  sum(rowSums(resum_moviment[-1L])) == 2200L,
  identical(
    sort(as.integer(rowSums(resum_moviment[-1L]))),
    c(220L, 1980L)
  )
)

# Les parelles diagonals representen canvis dins d'un mateix districte.
mateix <- resum_moviment[
  resum_moviment$tipus_moviment == "Dins del mateix districte", ,
  drop = FALSE
]
entre <- resum_moviment[
  resum_moviment$tipus_moviment == "Entre districtes", ,
  drop = FALSE
]
stopifnot(
  nrow(mateix) == 1L,
  nrow(entre) == 1L,
  sum(unlist(mateix[-1L])) == 220L,
  sum(unlist(entre[-1L])) == 1980L,
  mateix$numerics == 220L,
  entre$numerics == 1980L
)

# 8. Preparar les taules de control de qualitat i disponibilitat
control_qualitat <- resum_any
control_qualitat$cel_les_esperades <- 200L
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
  totals <- rowSums(taula[-1L])
  stopifnot(all(totals > 0L))
  data.frame(
    dimensio = dimensio,
    categoria = as.character(taula[[1L]]),
    cel_les_esperades = totals,
    numerics = taula$numerics,
    dos_punts = taula$dos_punts,
    guions = taula$guions,
    buits = taula$buits,
    altres = taula$altres,
    pct_numerics = round(100 * taula$numerics / totals, 2),
    stringsAsFactors = FALSE
  )
}

disponibilitat <- rbind(
  crea_disponibilitat(resum_sexe, "sexe"),
  crea_disponibilitat(resum_baixa, "districte_baixa"),
  crea_disponibilitat(resum_alta, "districte_alta"),
  crea_disponibilitat(resum_moviment, "tipus_moviment")
)
stopifnot(
  nrow(control_qualitat) == 11L,
  nrow(disponibilitat) == 2L + 10L + 10L + 2L,
  all(disponibilitat$cel_les_esperades > 0L),
  all(disponibilitat$pct_numerics == 100)
)

# 9. Notes metodologiques: abast i decisions pendents
notes <- c(
  "# F009 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Origen i abast",
  "- Font: Ajuntament de Barcelona, Portal Barcelona Dades.",
  "- Taula: Canvis de domicili per sexe i districte de baixa i districte d'alta.",
  "- URL: https://portaldades.ajuntament.barcelona.cat/ca/estad%C3%ADstiques/6i4tcqgth5",
  "- Exportacio manual: un ZIP amb `Taula estadistica.csv` i `Metadata.txt`.",
  "- Llicencia indicada a `Metadata.txt`: CC BY 4.0.",
  "- Exportacio original: 1997-2025; periode del TFM: 2015-2025.",
  "- Unitat publicada: nombre; la taula compta canvis de domicili, no necessàriament persones uniques.",
  "- Dimensions: 10 districtes de baixa, 10 districtes d'alta, 2 sexes (Dona i Home) i 11 anys del TFM.",
  "- No hi ha escala de barri ni informacio de titulacio academica en aquesta exportacio.",
  "- CSV original: CP1252 (Windows-1252), separador `;` i dues files de capcalera.",
  "- ZIP i MD5 dels dos fitxers interns verificats en el registre de procedencia.",
  "",
  "## Integritat i disponibilitat (2015-2025)",
  "- Graella completa: 2.200 cel.les = 11 anys x 10 districtes de baixa x 10 districtes d'alta x 2 sexes.",
  "- Les 2.200 cel.les son numeriques; no hi ha `..`, `-`, buits ni altres simbols.",
  "- No hi ha zeros publicats, claus duplicades ni combinacions absents.",
  "- Dona: 1.100 cel.les numeriques; Home: 1.100 cel.les numeriques.",
  "- Dins del mateix districte: 220 cel.les numeriques (10 parelles diagonals x 2 sexes x 11 anys).",
  "- Entre districtes: 1.980 cel.les numeriques (90 parelles x 2 sexes x 11 anys).",
  "- El nombre de cel.les no equival al nombre de canvis de domicili.",
  "",
  "## Limitacions i decisions pendents",
  "- Cal separar els canvis dins del mateix districte dels fluxos entre districtes.",
  "- Les dades permeten desagregar els fluxos per sexe, pero no establir desplacament per gentrificacio ni causalitat.",
  "- Aquesta font no proporciona directament moviments origen-destinacio entre barris.",
  "- Verificar comparabilitat temporal dels districtes i de la definicio dels canvis (DAT-04).",
  "- No interpretar automàticament els canvis de domicili com a persones diferents.",
  "- Revisar la comparabilitat conceptual amb F008 (titulacio) abans de contrastar totals.",
  "- L'auditoria inicial no defineix encara els indicadors de mobilitat residencial de D5.",
  "- Harmonitzacio, comparabilitat i indicadors: DAT-03, DAT-04 i IND-01.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F009.csv`: recompte per any.",
  "- `metadades/disponibilitat_categories_F009.csv`: recompte per sexe, districte de baixa, districte d'alta i tipus de moviment.",
  "- `metadades/registre_procedencia_F009.csv`: ZIP i empremtes MD5 dels fitxers interns.",
  "- No s'han modificat originals ni registre de procedencia, i no s'han imputat dades."
)

# 10. Escriure els tres fitxers sense sobreescriptures silencioses
carpeta_metadades <- "metadades"
dir.create(carpeta_metadades, recursive = TRUE, showWarnings = FALSE)

escriu_si_no_existeix_o_coincideix <- function(ruta, crea_temporal) {
  provisional <- tempfile(pattern = "F009_documentacio_")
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

ruta_control <- file.path(carpeta_metadades, "control_qualitat_F009.csv")
ruta_disponibilitat <- file.path(
  carpeta_metadades, "disponibilitat_categories_F009.csv"
)
ruta_notes <- file.path(carpeta_metadades, "notes_qualitat_F009.md")

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  write.csv(control_qualitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  write.csv(disponibilitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nRESUM DE COMPROVACIONS F009 - DEFINITIU\n")
cat("Cel.les analitzades (2015-2025):", nrow(llarg), "\n")
cat("Valors numerics:", sum(es_numeric), "\n")
cat("Simbol '..':", sum(es_dospunts), "\n")
cat("Simbol '-':", sum(es_guio), "\n")
cat("Buits i altres simbols:", sum(es_buit), "i", sum(es_altre), "\n")
cat("Claus duplicades: 0\n")
cat("MD5 verificats: ZIP, CSV intern i metadades\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat valors.\n")

cat("\nDOCUMENTACIO F009\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

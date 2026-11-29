# =============================================================================
# DAT-02.2 - Control de qualitat definitiu de F013-ALT
# Font: Nombre de persones registrades a l'atur per sexe
# Organisme: Ajuntament de Barcelona - Portal Barcelona Dades
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl
# Periode del TFM: 2015-2025 (mensual, 132 mesos)
# =============================================================================

# 1. Localitzar i verificar el ZIP i el registre de procedencia
carpeta <- "dades/originals/F013-ALT"
ruta_registre <- "metadades/registre_procedencia_F013-ALT.csv"
anys_tfm <- 2015:2025

stopifnot(
  dir.exists("scripts"),
  dir.exists("metadades"),
  dir.exists(carpeta),
  file.exists(ruta_registre)
)

fitxers_zip <- list.files(
  carpeta, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE
)
if (length(fitxers_zip) != 1L) {
  stop("F013-ALT: cal exactament un ZIP a dades/originals/F013-ALT/.")
}
ruta_zip <- fitxers_zip[[1L]]

registre <- utils::read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  check.names = FALSE, stringsAsFactors = FALSE
)

camps_registre <- c(
  "id_font", "fitxer", "url", "ruta_local", "mida_bytes", "md5",
  "fitxer_csv_intern", "md5_csv", "fitxer_metadades_intern",
  "md5_metadades", "unitat", "llicencia", "mesos_exportats", "mesos_tfm"
)
if (nrow(registre) != 1L ||
    !all(camps_registre %in% names(registre))) {
  stop("F013-ALT: registre de procedencia incomplet o inesperat.")
}

md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(
  identical(registre$id_font[[1L]], "F013-ALT"),
  identical(registre$fitxer[[1L]], basename(ruta_zip)),
  identical(registre$ruta_local[[1L]], ruta_zip),
  identical(tolower(registre$md5[[1L]]), tolower(md5_zip)),
  identical(registre$mida_bytes[[1L]], as.character(file.info(ruta_zip)$size)),
  grepl("f4zfy4mdvl", registre$url[[1L]], fixed = TRUE),
  identical(registre$fitxer_csv_intern[[1L]], "Taula estadistica.csv"),
  identical(registre$fitxer_metadades_intern[[1L]], "Metadata.txt"),
  identical(registre$unitat[[1L]], "Nombre"),
  identical(registre$llicencia[[1L]], "CC BY 4.0"),
  identical(registre$mesos_tfm[[1L]], "132")
)

# 2. Llegir els dos membres del ZIP i verificar-ne les empremtes
llegir_original_F013_ALT <- function(ruta, registre) {
  esperats <- c("Metadata.txt", "Taula estadistica.csv")
  membres <- utils::unzip(ruta, list = TRUE)$Name
  if (length(membres) != 2L || !setequal(membres, esperats)) {
    stop("F013-ALT: contingut del ZIP diferent del registrat.")
  }

  carpeta_temporal <- tempfile(pattern = "F013_ALT_qualitat_")
  dir.create(carpeta_temporal)
  on.exit(unlink(carpeta_temporal, recursive = TRUE), add = TRUE)

  utils::unzip(ruta, files = esperats, exdir = carpeta_temporal)
  ruta_csv <- file.path(carpeta_temporal, "Taula estadistica.csv")
  ruta_meta <- file.path(carpeta_temporal, "Metadata.txt")
  if (!all(file.exists(c(ruta_csv, ruta_meta)))) {
    stop("F013-ALT: no s'han pogut extreure els fitxers interns.")
  }

  md5_csv <- unname(as.character(tools::md5sum(ruta_csv)))
  md5_meta <- unname(as.character(tools::md5sum(ruta_meta)))
  if (!identical(tolower(md5_csv), tolower(registre$md5_csv[[1L]])) ||
      !identical(tolower(md5_meta), tolower(registre$md5_metadades[[1L]]))) {
    stop("F013-ALT: el MD5 d'algun membre no coincideix amb el registre.")
  }

  meta <- readLines(ruta_meta, warn = FALSE, encoding = "bytes")
  meta <- iconv(meta, from = "CP1252", to = "UTF-8", sub = NA)
  if (anyNA(meta) ||
      !any(grepl("f4zfy4mdvl", meta, fixed = TRUE)) ||
      !any(grepl("Unitat: Nombre", meta, fixed = TRUE)) ||
      !any(grepl("CC BY 4.0", meta, fixed = TRUE))) {
    stop("F013-ALT: metadades inesperades o error de codificacio.")
  }

  taula <- utils::read.table(
    ruta_csv, header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", fill = FALSE, check.names = FALSE,
    colClasses = "character", stringsAsFactors = FALSE,
    fileEncoding = "CP1252"
  )
  list(taula = taula, metadades = meta)
}

original <- llegir_original_F013_ALT(ruta_zip, registre)
taula <- original$taula

if (nrow(taula) != 172L ||
    ncol(taula) != 2L + as.integer(registre$mesos_exportats[[1L]]) ||
    !identical(names(taula)[1:2], c("Territori", "Sexe")) ||
    anyNA(taula[, 1:2]) ||
    any(!nzchar(trimws(taula$Territori))) ||
    any(!nzchar(trimws(taula$Sexe))) ||
    anyDuplicated(taula[, c("Territori", "Sexe")]) > 0L ||
    !setequal(unique(taula$Sexe), c("Dona", "Home"))) {
  stop("F013-ALT: estructura, sexes o claus del CSV inesperats.")
}

# 3. Reconstruir mesos i verificar els 132 mesos del TFM
capcaleres <- names(taula)[-(1:2)]
if (anyDuplicated(capcaleres) > 0L ||
    !all(grepl("20[0-9]{2}$", capcaleres))) {
  stop("F013-ALT: capcaleres mensuals duplicades o no reconegudes.")
}
anys_export <- as.integer(sub(".*(20[0-9]{2})$", "\\1", capcaleres))
mes_etiqueta <- sub("^[0-9]{1,2}[[:space:]]+", "", capcaleres)
mes_etiqueta <- sub("[[:space:]]+20[0-9]{2}$", "", mes_etiqueta)
mesos_oficials <- c(
  "Gen.", "Febr.", "Març", "Abr.", "Maig", "Juny",
  "Jul.", "Ag.", "Set.", "Oct.", "Nov.", "Des."
)
mesos_export <- match(mes_etiqueta, mesos_oficials)
if (anyNA(mesos_export) ||
    anyDuplicated(paste(anys_export, mesos_export, sep = "-")) > 0L ||
    length(capcaleres) != 154L ||
    !identical(range(anys_export), c(2014L, 2026L))) {
  stop("F013-ALT: mesos de l'exportacio incomplets o inconsistents.")
}

pos_tfm <- which(anys_export %in% anys_tfm)
if (length(pos_tfm) != 132L ||
    any(vapply(anys_tfm, function(any) {
      !setequal(mesos_export[anys_export == any], 1:12)
    }, logical(1)))) {
  stop("F013-ALT: cobertura mensual 2015-2025 incompleta.")
}

# 4. Classificar els territoris i les categories especials
territoris <- unique(taula$Territori)
districtes <- c(
  "Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
  "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó",
  "Nou Barris", "Sant Andreu (Districte)", "Sant Martí"
)
especials <- c("No consta (Districte)", "No consta (Barri)")
barris <- setdiff(territoris, c("Barcelona", districtes, especials))

if (length(territoris) != 86L ||
    anyDuplicated(territoris) > 0L ||
    !all(c("Barcelona", districtes, especials,
           "Sant Andreu (Barri)") %in% territoris) ||
    length(barris) != 73L ||
    !all(table(taula$Territori) == 2L)) {
  stop("F013-ALT: categories territorials inesperades.")
}

ambit <- ifelse(
  taula$Territori == "Barcelona", "ciutat",
  ifelse(taula$Territori %in% districtes, "districte",
         ifelse(taula$Territori %in% barris, "barri", "especial"))
)
if (!identical(sort(unique(ambit)),
               sort(c("ciutat", "districte", "barri", "especial")))) {
  stop("F013-ALT: classificacio territorial inesperada.")
}

# 5. Preparar les cel.les per a la diagnosi en memoria
matriu <- as.matrix(taula[, pos_tfm + 2L, drop = FALSE])
dades <- data.frame(
  any = rep(anys_export[pos_tfm], each = nrow(taula)),
  mes = rep(mesos_export[pos_tfm], each = nrow(taula)),
  territori = rep(taula$Territori, times = length(pos_tfm)),
  sexe = rep(taula$Sexe, times = length(pos_tfm)),
  ambit = rep(ambit, times = length(pos_tfm)),
  valor_original = as.vector(matriu),
  stringsAsFactors = FALSE
)

claus_duplicades <- anyDuplicated(
  dades[c("any", "mes", "territori", "sexe")]
)
if (nrow(dades) != 22704L || claus_duplicades > 0L) {
  stop("F013-ALT: nombre de cel.les o claus mensuals inesperats.")
}

v <- trimws(dades$valor_original)
es_buit <- is.na(v) | !nzchar(v)
es_numeric <- !es_buit & grepl("^[0-9]+(,[0-9]+)?$", v)
es_guio <- !es_buit & v == "-"
es_dos_punts <- !es_buit & v == ".."
es_nd <- !es_buit & tolower(v) == "nd"
es_nd_punt <- !es_buit & tolower(v) == "n.d."

dades$tipus_valor <- rep("altre", nrow(dades))
dades$tipus_valor[es_buit] <- "buit"
dades$tipus_valor[es_numeric] <- "numeric"
dades$tipus_valor[es_guio] <- "-"
dades$tipus_valor[es_dos_punts] <- ".."
dades$tipus_valor[es_nd] <- "nd"
dades$tipus_valor[es_nd_punt] <- "n.d."

dades$valor_numeric <- rep(NA_real_, nrow(dades))
dades$valor_numeric[es_numeric] <- suppressWarnings(as.numeric(
  gsub(",", ".", v[es_numeric], fixed = TRUE)
))
if (any(!is.finite(dades$valor_numeric[es_numeric]))) {
  stop("F013-ALT: conversio numerica fallida.")
}

# Els decimals son valors originals publicats: no s'arrodoneixen
dades$decimal_no_enter <-
  !is.na(dades$valor_numeric) &
  dades$valor_numeric != trunc(dades$valor_numeric)

# 6. Resums de cobertura, qualitat i distribucio dels guions
compta <- function(x, tipus) sum(x$tipus_valor == tipus)

resum_any <- do.call(rbind, lapply(anys_tfm, function(any) {
  x <- dades[dades$any == any, , drop = FALSE]
  data.frame(
    any = any,
    mesos = length(unique(x$mes)),
    territoris = length(unique(x$territori)),
    sexes = length(unique(x$sexe)),
    registres = nrow(x),
    numerics = compta(x, "numeric"),
    guions = compta(x, "-"),
    dos_punts = compta(x, ".."),
    nd = compta(x, "nd") + compta(x, "n.d."),
    buits = compta(x, "buit"),
    altres = compta(x, "altre"),
    decimals_no_enters = sum(x$decimal_no_enter),
    zeros = sum(x$valor_numeric == 0, na.rm = TRUE),
    negatius = sum(x$valor_numeric < 0, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))

resum_ambit_sexe <- do.call(rbind, lapply(
  c("ciutat", "districte", "barri", "especial"), function(a) {
    do.call(rbind, lapply(c("Dona", "Home"), function(s) {
      x <- dades[dades$ambit == a & dades$sexe == s, , drop = FALSE]
      nums <- x$valor_numeric[!is.na(x$valor_numeric)]
      data.frame(
        ambit = a,
        sexe = s,
        territoris = length(unique(x$territori)),
        registres = nrow(x),
        numerics = compta(x, "numeric"),
        guions = compta(x, "-"),
        decimals_no_enters = sum(x$decimal_no_enter),
        minim = if (length(nums)) min(nums) else NA_real_,
        maxim = if (length(nums)) max(nums) else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
  }
))

resum_guions <- do.call(rbind, lapply(anys_tfm, function(any) {
  x <- dades[dades$any == any & dades$tipus_valor == "-", , drop = FALSE]
  data.frame(
    any = any,
    guions = nrow(x),
    no_consta_districte = sum(x$territori == "No consta (Districte)"),
    no_consta_barri = sum(x$territori == "No consta (Barri)"),
    altres_territoris = sum(!(x$territori %in% especials)),
    stringsAsFactors = FALSE
  )
}))

mesos_incomplets <- 0L
for (any in anys_tfm) {
  for (mes in 1:12) {
    x <- dades[dades$any == any & dades$mes == mes, , drop = FALSE]
    if (nrow(x) != 172L ||
        length(unique(x$territori)) != 86L ||
        !setequal(unique(x$sexe), c("Dona", "Home"))) {
      mesos_incomplets <- mesos_incomplets + 1L
    }
  }
}

cat("\nDAT-02.2 - COBERTURA I QUALITAT F013-ALT PER ANY\n")
print(resum_any, row.names = FALSE)

cat("\nDAT-02.2 - DISPONIBILITAT F013-ALT PER AMBIT I SEXE\n")
print(resum_ambit_sexe, row.names = FALSE)

cat("\nDAT-02.2 - DISTRIBUCIO DELS GUIONS F013-ALT PER ANY\n")
print(resum_guions, row.names = FALSE)

cat("\nDAT-02.2 - COMPROVACIONS TERRITORIALS F013-ALT\n")
cat("Territoris totals:", length(territoris), "\n")
cat("Ciutat: 1; districtes:", length(districtes),
    "; barris:", length(barris), "; especials:", length(especials), "\n")
cat("Especials:", paste(especials, collapse = "; "), "\n")
cat("Sexes:", paste(sort(unique(taula$Sexe)), collapse = "; "), "\n")
cat("Sant Andreu (Districte):", "Sant Andreu (Districte)" %in% territoris,
    "; Sant Andreu (Barri):", "Sant Andreu (Barri)" %in% territoris, "\n")
cat("El CSV publica codis territorials: NO (noms; pendent DAT-04)\n")

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F013-ALT\n")
cat("Mesos exportats:", length(capcaleres), "\n")
cat("Periode del TFM: 2015-2025 (132 mesos)\n")
cat("Registres territori-sexe-mes:", nrow(dades), "\n")
cat("Valors numerics:", compta(dades, "numeric"), "\n")
cat("Valors '-':", compta(dades, "-"), "\n")
cat("Valors '..':", compta(dades, ".."), "\n")
cat("Valors 'nd' i 'n.d.':", compta(dades, "nd") + compta(dades, "n.d."), "\n")
cat("Buits i altres:", compta(dades, "buit"), "i", compta(dades, "altre"), "\n")
cat("Numerics amb part decimal no entera:", sum(dades$decimal_no_enter), "\n")
cat("Zeros:", sum(dades$valor_numeric == 0, na.rm = TRUE), "\n")
cat("Negatius:", sum(dades$valor_numeric < 0, na.rm = TRUE), "\n")
cat("Guions a 'No consta (Districte)':",
    sum(dades$tipus_valor == "-" & dades$territori == "No consta (Districte)"), "\n")
cat("Mesos amb registres incomplets:", mesos_incomplets, "\n")
cat("Claus duplicades:", claus_duplicades, "\n")
cat("MD5 originals verificats: 3 de 3\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial coherent; comprovacions definitives a continuacio.\n")



# 7. Control definitiu per any, ambit i sexe
# 11 anys x 4 ambits x 2 sexes = 88 registres
# Els territoris especials es mantenen separats dels territoris ordinaris
territoris_per_ambit <- c(
  ciutat = 1L, districte = 10L, barri = 73L, especial = 2L
)
ambits_ordre <- names(territoris_per_ambit)
sexes_ordre <- c("Dona", "Home")

control_qualitat <- do.call(rbind, lapply(anys_tfm, function(any) {
  do.call(rbind, lapply(ambits_ordre, function(a) {
    do.call(rbind, lapply(sexes_ordre, function(s) {
      x <- dades[
        dades$any == any & dades$ambit == a & dades$sexe == s,
        , drop = FALSE
      ]
      nums <- x$valor_numeric[!is.na(x$valor_numeric)]
      data.frame(
        any = any,
        ambit = a,
        sexe = s,
        mesos = length(unique(x$mes)),
        territoris = length(unique(x$territori)),
        registres = nrow(x),
        numerics = compta(x, "numeric"),
        guions = compta(x, "-"),
        dos_punts = compta(x, ".."),
        nd = compta(x, "nd"),
        nd_punt = compta(x, "n.d."),
        buits = compta(x, "buit"),
        altres = compta(x, "altre"),
        decimals_no_enters = sum(x$decimal_no_enter),
        zeros = sum(nums == 0),
        negatius = sum(nums < 0),
        claus_duplicades = sum(duplicated(
          x[c("any", "mes", "territori", "sexe")]
        )),
        cobertura_completa =
          nrow(x) == 12L * territoris_per_ambit[[a]] &&
          setequal(unique(x$mes), 1:12) &&
          length(unique(x$territori)) == territoris_per_ambit[[a]],
        minim = if (length(nums)) min(nums) else NA_real_,
        maxim = if (length(nums)) max(nums) else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
  }))
}))
rownames(control_qualitat) <- NULL

# 8. Disponibilitat global per ambit i sexe
# L'indicador es un recompte publicat com a 'Nombre', no una taxa.
disponibilitat <- do.call(rbind, lapply(ambits_ordre, function(a) {
  do.call(rbind, lapply(sexes_ordre, function(s) {
    x <- dades[dades$ambit == a & dades$sexe == s, , drop = FALSE]
    nums <- x$valor_numeric[!is.na(x$valor_numeric)]
    data.frame(
      variable = "atur_registrat_sexe",
      ambit = a,
      sexe = s,
      mesos = length(unique(paste(x$any, x$mes, sep = "-"))),
      territoris = length(unique(x$territori)),
      registres = nrow(x),
      numerics = compta(x, "numeric"),
      guions = compta(x, "-"),
      dos_punts = compta(x, ".."),
      nd = compta(x, "nd"),
      nd_punt = compta(x, "n.d."),
      buits = compta(x, "buit"),
      altres = compta(x, "altre"),
      decimals_no_enters = sum(x$decimal_no_enter),
      zeros = sum(nums == 0),
      negatius = sum(nums < 0),
      minim = if (length(nums)) min(nums) else NA_real_,
      maxim = if (length(nums)) max(nums) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
}))
rownames(disponibilitat) <- NULL

# 9. Validacions de consistencia abans de generar documentacio
n_no_consta_districte <- sum(
  dades$tipus_valor == "-" &
    dades$territori == "No consta (Districte)"
)
guions_fora_periode <- sum(
  dades$tipus_valor == "-" & !(dades$any %in% 2015:2022)
)

stopifnot(
  nrow(control_qualitat) == 88L,
  nrow(disponibilitat) == 8L,
  nrow(dades) == 22704L,
  all(control_qualitat$cobertura_completa),
  all(control_qualitat$mesos == 12L),
  all(disponibilitat$mesos == 132L),
  all(control_qualitat$registres == 12L *
        as.integer(territoris_per_ambit[control_qualitat$ambit])),
  all(disponibilitat$registres == 132L *
        as.integer(territoris_per_ambit[disponibilitat$ambit])),
  sum(control_qualitat$registres) == nrow(dades),
  sum(disponibilitat$registres) == nrow(dades),
  sum(control_qualitat$numerics) == 22512L,
  sum(disponibilitat$numerics) == 22512L,
  sum(control_qualitat$guions) == 192L,
  sum(disponibilitat$guions) == 192L,
  sum(control_qualitat$decimals_no_enters) == 21120L,
  sum(disponibilitat$decimals_no_enters) == 21120L,
  all(control_qualitat$registres ==
        control_qualitat$numerics + control_qualitat$guions +
        control_qualitat$dos_punts + control_qualitat$nd +
        control_qualitat$nd_punt + control_qualitat$buits +
        control_qualitat$altres),
  all(disponibilitat$registres ==
        disponibilitat$numerics + disponibilitat$guions +
        disponibilitat$dos_punts + disponibilitat$nd +
        disponibilitat$nd_punt + disponibilitat$buits +
        disponibilitat$altres),
  all(control_qualitat$zeros == 0L),
  all(control_qualitat$negatius == 0L),
  sum(control_qualitat$claus_duplicades) == 0L,
  mesos_incomplets == 0L,
  claus_duplicades == 0L,
  n_no_consta_districte == 192L,
  guions_fora_periode == 0L,
  sum(dades$tipus_valor == "-" & dades$sexe == "Dona") == 96L,
  sum(dades$tipus_valor == "-" & dades$sexe == "Home") == 96L,
  all(resum_guions$guions[resum_guions$any <= 2022] == 24L),
  all(resum_guions$guions[resum_guions$any >= 2023] == 0L)
)

# 10. Notes metodologiques
notes <- c(
  "# F013-ALT - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Font, procedencia i format",
  "- Font: Ajuntament de Barcelona, Portal Barcelona Dades, 'Nombre de persones registrades a l'atur per sexe'.",
  "- URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl",
  paste0("- Original: `", ruta_zip, "` (conservat sense modificacions)."),
  "- ZIP: `Taula estadistica.csv` i `Metadata.txt`; llicencia CC BY 4.0 segons les metadades originals.",
  "- Data de publicacio de l'exportacio: 2026-11-29T10:40:38Z (segons `Metadata.txt` de l'original revisat).",
  "- CSV: separador `;`, decimals amb coma, codificacio Windows-1252.",
  "- La unitat publicada es `Nombre`. No es converteix en taxa ni s'assumeix que tots els valors siguin nombres enters de persones.",
  "- Integritat verificada: MD5 del ZIP, del CSV intern i de `Metadata.txt` contrastats amb `metadades/registre_procedencia_F013-ALT.csv` (3/3).",
  "",
  "## Cobertura i territoris",
  "- L'exportacio abasta gener de 2014 - octubre de 2026 (154 mesos); l'analisi usa nomes 2015-2025.",
  "- Periode del TFM: 132 mensualitats completes (12 per any).",
  "- Cada mes conte 86 categories territorials x 2 sexes = 172 cel.les: ciutat (1), districtes (10), barris (73) i especials (2).",
  "- Categories de sexe: `Dona` i `Home`, sense altres categories a l'exportacio.",
  "- Categories especials: `No consta (Districte)` i `No consta (Barri)`; no assignar-les a un barri o districte concret.",
  "- El CSV publica noms territorials, no codis oficials; distingeix `Sant Andreu (Districte)` i `Sant Andreu (Barri)`.",
  "- Total potencial i observat: 22704 cel.les territori-sexe-mes; cap mes incomplet ni clau duplicada.",
  "",
  "## Disponibilitat i representacio numerica",
  "- Valors numerics: 22512; simbol `-`: 192; `..`, `nd`, `n.d.`, buits o altres: 0.",
  "- Dels 22512 valors numerics, 21120 tenen part decimal no nul.la; no s'arrodoneixen ni s'imputen.",
  "- Cap valor numeric igual a zero o negatiu en el periode 2015-2025.",
  "- Els 192 guions se situen exclusivament a `No consta (Districte)` entre 2015 i 2022: 24 per any (12 mesos x 2 sexes).",
  "- De 2023 a 2025, `No consta (Districte)` conte valors numerics publicats; el canvi de disponibilitat requereix revisio metodologica.",
  "- `No consta (Barri)` conte valors numerics en tot el periode, inclosos els anys amb guions en l'altra categoria especial.",
  "- El significat oficial del simbol `-` no s'ha determinat amb aquestes comprovacions; conservar-lo diferenciat i no convertir-lo a zero.",
  "- El significat dels decimals en una variable publicada com a `Nombre` continua pendent de confirmacio oficial.",
  "",
  "## Criteris per a les fases posteriors",
  "- DAT-03: conservar separadament els guions i els valors numerics; no fer imputacions ni arrodoniments automatics.",
  "- DAT-04: verificar correspondencia exacta dels noms de territori amb els codis oficials, estabilitat temporal i tractament de `No consta`.",
  "- DAT-04: confirmar la definicio de la variable, la representacio decimal i el canvi de disponibilitat dels guions abans d'harmonitzar.",
  "- IND-01: si es resumeix anualment, justificar l'agregacio temporal sense confondre nivells de recompte amb taxes ni sumar mesos com si fossin persones diferents.",
  "- F013-ALT aporta desagregacio per sexe; no s'equipara directament al 'pes de l'atur' de F013, que es una mesura relativa.",
  "- La font es contextual i no identifica per si sola processos de gentrificacio o desplacament involuntari.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F013-ALT.csv`: 88 files (11 anys x 4 ambits x 2 sexes).",
  "- `metadades/disponibilitat_categories_F013-ALT.csv`: 8 files (4 ambits x 2 sexes).",
  "- `metadades/registre_procedencia_F013-ALT.csv`: registre de procedencia anterior, sense modificacions.",
  "- L'script no sobreescriu fitxers de documentacio preexistents amb contingut diferent."
)

# 11. Generacio segura de fitxers de metadades
# Preparem els tres temporals. Comprovem tots els existents abans d'escriure
fitxers_destinacio <- c(
  "metadades/control_qualitat_F013-ALT.csv",
  "metadades/disponibilitat_categories_F013-ALT.csv",
  "metadades/notes_qualitat_F013-ALT.md"
)

temporals <- vapply(seq_along(fitxers_destinacio), function(i) {
  tempfile(pattern = paste0("F013_ALT_doc_", i, "_"), tmpdir = "metadades")
}, character(1))

tryCatch({
  utils::write.csv(control_qualitat, temporals[[1]], row.names = FALSE,
                   fileEncoding = "UTF-8")
  utils::write.csv(disponibilitat, temporals[[2]], row.names = FALSE,
                   fileEncoding = "UTF-8")
  writeLines(enc2utf8(notes), temporals[[3]], useBytes = TRUE)

  for (i in seq_along(fitxers_destinacio)) {
    if (!file.exists(temporals[[i]]) ||
        is.na(file.info(temporals[[i]])$size) ||
        file.info(temporals[[i]])$size == 0L) {
      stop("F013-ALT: temporal de documentacio buit o inexistent.")
    }
    if (file.exists(fitxers_destinacio[[i]])) {
      md5_actual <- unname(as.character(tools::md5sum(
        fitxers_destinacio[[i]]
      )))
      md5_nou <- unname(as.character(tools::md5sum(temporals[[i]])))
      if (!identical(md5_actual, md5_nou)) {
        stop("F013-ALT: fitxer existent diferent, no se sobreescriu: ",
             fitxers_destinacio[[i]])
      }
    }
  }

  for (i in seq_along(fitxers_destinacio)) {
    if (!file.exists(fitxers_destinacio[[i]]) &&
        !file.copy(temporals[[i]], fitxers_destinacio[[i]],
                   overwrite = FALSE)) {
      stop("F013-ALT: no s'ha pogut crear: ", fitxers_destinacio[[i]])
    }
  }
}, finally = {
  unlink(temporals)
})

# 12. Resum i sortida final
cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F013-ALT - DEFINITIU\n")
cat("Registres territori-sexe-mes:", nrow(dades), "\n")
cat("Periode del TFM: 2015-2025 (132 mesos)\n")
cat("Territoris per mes: 86 (1 ciutat, 10 districtes, 73 barris, 2 especials)\n")
cat("Sexes: Dona; Home\n")
cat("Valors numerics:", compta(dades, "numeric"), "\n")
cat("Valors '-':", compta(dades, "-"), "\n")
cat("Numerics amb part decimal no entera:", sum(dades$decimal_no_enter), "\n")
cat("Guions a No consta (Districte), 2015-2022:",
    n_no_consta_districte, "\n")
cat("Buits i altres:", compta(dades, "buit"), "i",
    compta(dades, "altre"), "\n")
cat("Zeros:", sum(dades$valor_numeric == 0, na.rm = TRUE), "\n")
cat("Negatius:", sum(dades$valor_numeric < 0, na.rm = TRUE), "\n")
cat("Claus duplicades:", claus_duplicades, "\n")
cat("Mesos incomplets:", mesos_incomplets, "\n")
cat("MD5 originals verificats: 3 de 3\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat ni arrodonit valors.\n")

cat("\nDAT-02.2 - DOCUMENTACIO F013-ALT\n")
cat("Control de qualitat:", fitxers_destinacio[[1]], "\n")
cat("Disponibilitat per categoria:", fitxers_destinacio[[2]], "\n")
cat("Notes metodologiques:", fitxers_destinacio[[3]], "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

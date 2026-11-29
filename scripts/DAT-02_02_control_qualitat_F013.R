# =============================================================================
# DAT-02.2 - Control de qualitat definitiu de F013
# Font: Pes de l'atur (Portal Barcelona Dades, Ajuntament de Barcelona)
# URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/av935yrhx9
# Periode del TFM: 2015-2025, periodicitat mensual
# =============================================================================

# 1. Comprovar rutes i registre de procedencia
carpeta <- "dades/originals/F013"
ruta_registre <- "metadades/registre_procedencia_F013.csv"
anys_tfm <- 2015:2025

stopifnot(dir.exists("scripts"), dir.exists("metadades"),
          dir.exists(carpeta), file.exists(ruta_registre))

fitxers_zip <- list.files(carpeta, pattern = "\\.zip$",
                          full.names = TRUE, ignore.case = TRUE)
if (length(fitxers_zip) != 1L) {
  stop("F013: cal exactament un ZIP a dades/originals/F013/.")
}
ruta_zip <- fitxers_zip[[1L]]

registre <- utils::read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  check.names = FALSE, stringsAsFactors = FALSE
)

camps_registre <- c(
  "id_font", "fitxer", "ruta_local", "md5", "url",
  "fitxer_csv_intern", "md5_csv", "fitxer_metadades_intern",
  "md5_metadades", "mesos_exportats", "mesos_tfm"
)
if (nrow(registre) != 1L || !all(camps_registre %in% names(registre))) {
  stop("F013: registre de procedencia incomplet o inesperat.")
}

md5_zip <- unname(as.character(tools::md5sum(ruta_zip)))
stopifnot(
  identical(registre$id_font[[1L]], "F013"),
  identical(registre$fitxer[[1L]], basename(ruta_zip)),
  identical(registre$ruta_local[[1L]], ruta_zip),
  identical(registre$md5[[1L]], md5_zip),
  grepl("av935yrhx9", registre$url[[1L]], fixed = TRUE),
  identical(registre$fitxer_csv_intern[[1L]], "Taula estadistica.csv"),
  identical(registre$fitxer_metadades_intern[[1L]], "Metadata.txt"),
  identical(registre$mesos_tfm[[1L]], "132")
)

# 2. Verificar MD5 interns i llegir el ZIP en una carpeta temporal
llegir_original_F013 <- function(ruta, registre) {
  esperats <- c("Metadata.txt", "Taula estadistica.csv")
  index <- utils::unzip(ruta, list = TRUE)$Name
  if (length(index) != 2L || !setequal(index, esperats)) {
    stop("F013: contingut del ZIP inesperat.")
  }

  temporal <- tempfile(pattern = "F013_qualitat_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  utils::unzip(ruta, files = esperats, exdir = temporal)

  ruta_csv <- file.path(temporal, "Taula estadistica.csv")
  ruta_meta <- file.path(temporal, "Metadata.txt")
  if (!all(file.exists(c(ruta_csv, ruta_meta)))) {
    stop("F013: no s'han extret correctament els fitxers interns.")
  }

  md5_csv <- unname(as.character(tools::md5sum(ruta_csv)))
  md5_meta <- unname(as.character(tools::md5sum(ruta_meta)))
  if (!identical(md5_csv, registre$md5_csv[[1L]]) ||
      !identical(md5_meta, registre$md5_metadades[[1L]])) {
    stop("F013: els MD5 dels fitxers interns no coincideixen amb el registre.")
  }

  # El ZIP oficial conte text en Windows-1252. Convertir nomes en memoria
  llegir_cp1252 <- function(fitxer) {
    bytes <- readLines(fitxer, warn = FALSE, encoding = "bytes")
    resultat <- iconv(bytes, from = "CP1252", to = "UTF-8", sub = NA)
    if (anyNA(resultat)) stop("F013: error de codificacio CP1252.")
    resultat
  }

  metadades <- llegir_cp1252(ruta_meta)
  stopifnot(
    any(grepl("av935yrhx9", metadades, fixed = TRUE)),
    any(grepl("Unitat: Taxa", metadades, fixed = TRUE))
  )

  linies <- llegir_cp1252(ruta_csv)
  taula <- utils::read.table(
    text = paste(linies, collapse = "\n"),
    header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", fill = FALSE,
    colClasses = "character", check.names = FALSE,
    stringsAsFactors = FALSE
  )
  list(taula = taula, metadades = metadades)
}

original <- llegir_original_F013(ruta_zip, registre)
taula <- original$taula

if (nrow(taula) != 84L ||
    ncol(taula) != 1L + as.integer(registre$mesos_exportats[[1L]]) ||
    !identical(names(taula)[[1L]], "Territori")) {
  stop("F013: estructura del CSV diferent de la registrada.")
}

# 3. Interpretar mesos i comprovar cobertura temporal
capcaleres <- names(taula)[-1L]
if (anyDuplicated(capcaleres) > 0L ||
    !all(grepl("20[0-9]{2}$", capcaleres))) {
  stop("F013: columnes mensuals duplicades o amb anys no reconeguts.")
}

anys_export <- as.integer(sub(".*(20[0-9]{2})$", "\\1", capcaleres))
mes_nom <- sub("^[0-9]{1,2}[[:space:]]+", "", capcaleres)
mes_nom <- sub("[[:space:]]+20[0-9]{2}$", "", mes_nom)
mesos_oficials <- c(
  "Gen.", "Febr.", "Març", "Abr.", "Maig", "Juny",
  "Jul.", "Ag.", "Set.", "Oct.", "Nov.", "Des."
)
mesos_export <- match(mes_nom, mesos_oficials)
if (anyNA(mesos_export) ||
    anyDuplicated(paste(anys_export, mesos_export, sep = "-")) > 0L) {
  stop("F013: algun mes no es reconeix o alguna mensualitat es duplicada.")
}

pos_tfm <- which(anys_export %in% anys_tfm)
mesos_per_any <- vapply(anys_tfm, function(any) {
  sum(anys_export == any)
}, integer(1))
if (length(pos_tfm) != 132L || any(mesos_per_any != 12L) ||
    any(vapply(anys_tfm, function(any) {
      !setequal(mesos_export[anys_export == any], 1:12)
    }, logical(1)))) {
  stop("F013: cobertura mensual 2015-2025 incompleta o inconsistent.")
}

# 4. Identificar ciutat, districtes i barris sense aproximar els noms
territoris <- trimws(taula$Territori)
districtes <- c(
  "Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
  "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó",
  "Nou Barris", "Sant Andreu (Districte)", "Sant Martí"
)
ambits <- ifelse(
  territoris == "Barcelona", "ciutat",
  ifelse(territoris %in% districtes, "districte", "barri")
)
if (anyNA(territoris) || any(!nzchar(territoris)) ||
    anyDuplicated(territoris) > 0L ||
    !all(districtes %in% territoris) ||
    !"Sant Andreu (Barri)" %in% territoris ||
    sum(ambits == "ciutat") != 1L ||
    sum(ambits == "districte") != 10L ||
    sum(ambits == "barri") != 73L) {
  stop("F013: cal revisar els noms o els ambits territorials.")
}

# 5. Construir un diagnostic mensual en memoria (sense desar-lo)
matriu <- as.matrix(taula[, pos_tfm + 1L, drop = FALSE])
dades <- data.frame(
  any = rep(anys_export[pos_tfm], each = nrow(taula)),
  mes = rep(mesos_export[pos_tfm], each = nrow(taula)),
  territori = rep(territoris, times = length(pos_tfm)),
  ambit = rep(ambits, times = length(pos_tfm)),
  valor_original = as.vector(matriu),
  stringsAsFactors = FALSE
)

claus_duplicades <- anyDuplicated(dades[c("any", "mes", "territori")])
if (nrow(dades) != 11088L || claus_duplicades > 0L) {
  stop("F013: nombre de registres o claus mensuals inesperats.")
}

v <- trimws(dades$valor_original)
es_buit <- is.na(v) | !nzchar(v)
es_numeric <- !es_buit & grepl("^[+-]?[0-9]+([,.][0-9]+)?$", v)
es_dos_punts <- !es_buit & v == ".."
es_guio <- !es_buit & v == "-"
es_nd <- !es_buit & tolower(v) == "nd"
es_nd_punt <- !es_buit & tolower(v) == "n.d."

# Conservar els tipus no numerics diferenciats; no imputar ni corregir
dades$tipus_valor <- rep("altre", nrow(dades))
dades$tipus_valor[es_buit] <- "buit"
dades$tipus_valor[es_numeric] <- "numeric"
dades$tipus_valor[es_dos_punts] <- ".."
dades$tipus_valor[es_guio] <- "-"
dades$tipus_valor[es_nd] <- "nd"
dades$tipus_valor[es_nd_punt] <- "n.d."

dades$valor_numeric <- rep(NA_real_, nrow(dades))
dades$valor_numeric[es_numeric] <- suppressWarnings(as.numeric(
  gsub(",", ".", v[es_numeric], fixed = TRUE)
))
if (any(!is.finite(dades$valor_numeric[es_numeric]))) {
  stop("F013: error en convertir algun valor numeric.")
}

# 6. Resums per any, per ambit i de possibles anomalies
compta <- function(x, tipus) sum(x$tipus_valor == tipus)

resum_any <- do.call(rbind, lapply(anys_tfm, function(any) {
  x <- dades[dades$any == any, , drop = FALSE]
  data.frame(
    any = any,
    mesos = length(unique(x$mes)),
    territoris = length(unique(x$territori)),
    registres = nrow(x),
    numerics = compta(x, "numeric"),
    dos_punts = compta(x, ".."),
    guions = compta(x, "-"),
    nd = compta(x, "nd") + compta(x, "n.d."),
    buits = compta(x, "buit"),
    altres = compta(x, "altre"),
    zeros = sum(x$valor_numeric == 0, na.rm = TRUE),
    negatius = sum(x$valor_numeric < 0, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}))

resum_ambit <- do.call(rbind, lapply(
  c("ciutat", "districte", "barri"), function(ambit) {
    x <- dades[dades$ambit == ambit, , drop = FALSE]
    nums <- x$valor_numeric[!is.na(x$valor_numeric)]
    data.frame(
      ambit = ambit,
      territoris = length(unique(x$territori)),
      registres = nrow(x),
      numerics = compta(x, "numeric"),
      no_numerics = sum(x$tipus_valor != "numeric"),
      zeros = sum(nums == 0),
      negatius = sum(nums < 0),
      minim = if (length(nums)) round(min(nums), 2) else NA_real_,
      maxim = if (length(nums)) round(max(nums), 2) else NA_real_,
      stringsAsFactors = FALSE
    )
  }
))

fora_interval <- !is.na(dades$valor_numeric) &
  (dades$valor_numeric < 0 | dades$valor_numeric > 100)
mesos_incomplets <- 0L
for (any in anys_tfm) {
  for (mes in 1:12) {
    if (sum(dades$any == any & dades$mes == mes) != 84L) {
      mesos_incomplets <- mesos_incomplets + 1L
    }
  }
}

cat("\nDAT-02.2 - COBERTURA I QUALITAT F013 PER ANY\n")
print(resum_any, row.names = FALSE)
cat("\nDAT-02.2 - DISPONIBILITAT F013 PER AMBIT\n")
print(resum_ambit, row.names = FALSE)

cat("\nDAT-02.2 - COMPROVACIONS TERRITORIALS F013\n")
cat("Territoris totals:", length(territoris), "\n")
cat("Ciutat:", sum(ambits == "ciutat"),
    "; districtes:", sum(ambits == "districte"),
    "; barris:", sum(ambits == "barri"), "\n")
cat("Territoris duplicats:", anyDuplicated(territoris), "\n")
cat("Sant Andreu (Districte):", "Sant Andreu (Districte)" %in% territoris,
    "; Sant Andreu (Barri):", "Sant Andreu (Barri)" %in% territoris, "\n")
cat("El CSV publica codis territorials: NO (noms; codificacio pendent DAT-04)\n")

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F013\n")
cat("Mesos exportats:", length(capcaleres), "\n")
cat("Periode del TFM: 2015-2025 (132 mesos)\n")
cat("Registres territorials-mes:", nrow(dades), "\n")
cat("Valors numerics:", sum(dades$tipus_valor == "numeric"), "\n")
cat("Valors '..':", sum(dades$tipus_valor == ".."), "\n")
cat("Valors '-':", sum(dades$tipus_valor == "-"), "\n")
cat("Valors 'nd' i 'n.d.':", sum(dades$tipus_valor %in% c("nd", "n.d.")), "\n")
cat("Buits i altres:", sum(dades$tipus_valor == "buit"), "i",
    sum(dades$tipus_valor == "altre"), "\n")
cat("Zeros:", sum(dades$valor_numeric == 0, na.rm = TRUE), "\n")
cat("Negatius:", sum(dades$valor_numeric < 0, na.rm = TRUE), "\n")
cat("Valors fora de 0-100:", sum(fora_interval), "\n")
cat("Mesos amb registres territorials incomplets:", mesos_incomplets, "\n")
cat("Claus duplicades:", claus_duplicades, "\n")
cat("MD5 originals verificats: 3 de 3\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial coherent; comprovacions definitives a continuacio.\n")



# 7. Control de qualitat per any i ambit territorial
# La font publica un sol indicador mensual (pes de l'atur)
# Cada any te 12 mesos; cada mes, 1 ciutat, 10 districtes i 73 barris
ambits_esperats <- c(ciutat = 1L, districte = 10L, barri = 73L)
compta_tipus <- function(x, etiqueta) sum(x$tipus_valor == etiqueta)

control_qualitat <- do.call(rbind, lapply(anys_tfm, function(any) {
  do.call(rbind, lapply(names(ambits_esperats), function(ambit) {
    x <- dades[dades$any == any & dades$ambit == ambit, , drop = FALSE]
    valors_valids <- x$valor_numeric[!is.na(x$valor_numeric)]
    data.frame(
      any = any,
      ambit = ambit,
      mesos = length(unique(x$mes)),
      territoris = length(unique(x$territori)),
      registres = nrow(x),
      numerics = compta_tipus(x, "numeric"),
      dos_punts = compta_tipus(x, ".."),
      guions = compta_tipus(x, "-"),
      nd = compta_tipus(x, "nd"),
      nd_punt = compta_tipus(x, "n.d."),
      buits = compta_tipus(x, "buit"),
      altres = compta_tipus(x, "altre"),
      zeros = sum(valors_valids == 0),
      negatius = sum(valors_valids < 0),
      fora_0_100 = sum(valors_valids < 0 | valors_valids > 100),
      claus_duplicades = sum(duplicated(x[c("any", "mes", "territori")])),
      cobertura_completa = nrow(x) == 12L * ambits_esperats[[ambit]] &&
        length(unique(x$mes)) == 12L &&
        setequal(x$mes, 1:12) &&
        length(unique(x$territori)) == ambits_esperats[[ambit]],
      minim = if (length(valors_valids)) min(valors_valids) else NA_real_,
      maxim = if (length(valors_valids)) max(valors_valids) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
}))
rownames(control_qualitat) <- NULL

# 8. Disponibilitat agregada per ambit territorial
disponibilitat <- do.call(rbind, lapply(names(ambits_esperats), function(ambit) {
  x <- dades[dades$ambit == ambit, , drop = FALSE]
  nums <- x$valor_numeric[!is.na(x$valor_numeric)]
  data.frame(
    variable = "pes_atur",
    ambit = ambit,
    mesos = length(unique(paste(x$any, x$mes, sep = "-"))),
    territoris = length(unique(x$territori)),
    registres = nrow(x),
    numerics = compta_tipus(x, "numeric"),
    dos_punts = compta_tipus(x, ".."),
    guions = compta_tipus(x, "-"),
    nd = compta_tipus(x, "nd"),
    nd_punt = compta_tipus(x, "n.d."),
    buits = compta_tipus(x, "buit"),
    altres = compta_tipus(x, "altre"),
    zeros = sum(nums == 0),
    negatius = sum(nums < 0),
    fora_0_100 = sum(nums < 0 | nums > 100),
    minim = if (length(nums)) min(nums) else NA_real_,
    maxim = if (length(nums)) max(nums) else NA_real_,
    stringsAsFactors = FALSE
  )
}))
rownames(disponibilitat) <- NULL

# Validacions de consistencia del resultat final, independents de la impressio
stopifnot(
  nrow(control_qualitat) == 33L,
  nrow(disponibilitat) == 3L,
  nrow(dades) == 11088L,
  all(control_qualitat$cobertura_completa),
  sum(control_qualitat$registres) == nrow(dades),
  sum(control_qualitat$numerics) == 11088L,
  sum(disponibilitat$registres) == nrow(dades),
  sum(disponibilitat$numerics) == 11088L,
  all(control_qualitat$registres == 12L *
        as.integer(ambits_esperats[control_qualitat$ambit])),
  all(disponibilitat$mesos == 132L),
  all(control_qualitat$numerics + control_qualitat$dos_punts +
        control_qualitat$guions + control_qualitat$nd +
        control_qualitat$nd_punt + control_qualitat$buits +
        control_qualitat$altres == control_qualitat$registres),
  all(disponibilitat$numerics + disponibilitat$dos_punts +
        disponibilitat$guions + disponibilitat$nd +
        disponibilitat$nd_punt + disponibilitat$buits +
        disponibilitat$altres == disponibilitat$registres),
  sum(control_qualitat$zeros) == 0L,
  sum(control_qualitat$negatius) == 0L,
  sum(control_qualitat$fora_0_100) == 0L,
  sum(control_qualitat$claus_duplicades) == 0L,
  all(disponibilitat$numerics == disponibilitat$registres),
  mesos_incomplets == 0L,
  claus_duplicades == 0L
)

# 9. Notes metodologiques i limitacions
notes <- c(
  "# F013 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Font i procedencia",
  "- Font: Ajuntament de Barcelona, Portal Barcelona Dades, 'Pes de l'atur'.",
  "- URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/av935yrhx9",
  "- Original: `dades/originals/F013/Taula estadistica - Pes de l’atur.zip`.",
  "- El ZIP conté `Taula estadistica.csv` i `Metadata.txt`; llicencia indicada a les metadades: CC BY 4.0.",
  "- CSV separat per punt i coma, decimal amb coma i text codificat en Windows-1252.",
  "- Unitat a `Metadata.txt`: `Taxa`. L'indicador es 'pes de l'atur'; no s'ha d'equiparar a la taxa d'atur EPA.",
  "- La integritat del ZIP, el CSV i `Metadata.txt` es verifica mitjancant tres MD5 contrastats amb `metadades/registre_procedencia_F013.csv`.",
  "",
  "## Cobertura i estructura",
  "- L'exportacio conte 178 mesos entre gener de 2012 i octubre de 2026; s'analitza exclusivament 2015-2025.",
  "- Periode del TFM: 132 mesos (12 per any, 2015-2025), tots presents.",
  "- Cada mes te 84 territoris: Barcelona (ciutat), 10 districtes i 73 barris.",
  "- Total de 11088 cel.les territori-mes (132 x 84), totes numeriques i sense duplicats.",
  "- La taula original publica els noms territorials, sense codis oficials de barri ni de districte.",
  "- Les capcaleres originals corresponen a dates mensuals (per exemple, 31 Gen. 2012); no s'interpreten com a mitjanes anuals.",
  "",
  "## Qualitat i disponibilitat dels valors",
  "- Valors numerics: 11088 de 11088 (100 %).",
  "- Valors `..`, `-`, `nd`, `n.d.`, buits o altres simbols: 0.",
  "- Zeros: 0; negatius: 0; valors fora de l'interval 0-100: 0.",
  "- No hi ha mesos amb menys de 84 territoris, claus territori-any-mes duplicades ni noms territorials duplicats.",
  "- Rang de valors a ciutat: 5,30-9,64; districtes: 3,06-13,46; barris: 2,30-21,15.",
  "- El control comprova les variables tal com s'han exportat: no s'han corregit, imputat ni agregat valors.",
  "",
  "## Comparabilitat territorial i temporal",
  "- La denominacio 'Sant Andreu (Districte)' es diferencia de 'Sant Andreu (Barri)' a l'original.",
  "- DAT-04: verificar la correspondencia exacta de cada nom amb els codis oficials, sense correspondencies aproximades ni assignacions automatiques.",
  "- DAT-04: comprovar definicions, denominador, canvis metodologics i comparabilitat temporal de l'indicador abans de construir series definitives.",
  "- IND-01: decidir i justificar l'agregacio temporal dels dotze valors mensuals per any (mitjana anual, mes de referencia o altra), mantenint la serie mensual original.",
  "- L'indicador descriu atur registrat, no acredita per si sol processos de gentrificacio o desplacament involuntari.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F013.csv`: 33 files (11 anys x 3 ambits territorials).",
  "- `metadades/disponibilitat_categories_F013.csv`: 3 files (1 indicador x 3 ambits territorials).",
  "- `metadades/registre_procedencia_F013.csv`: registre previ, sense modificacions.",
  "- L'script no sobreescriu documentacio preexistent que difereixi del resultat nou."
)

# 10. Escriure metadades de manera segura
# Si els fitxers existeixen i son identics, no es modifiquen
# Si existeixen amb contingut diferent, s'atura sense sobreescriure'ls
escriu_si_no_existeix_o_coincideix <- function(ruta, crea_temporal) {
  provisional <- tempfile(pattern = "F013_documentacio_", tmpdir = dirname(ruta))
  on.exit(unlink(provisional), add = TRUE)
  crea_temporal(provisional)
  if (!file.exists(provisional) || is.na(file.info(provisional)$size) ||
      file.info(provisional)$size == 0L) {
    stop("F013: no s'ha generat el temporal per a: ", ruta)
  }
  if (file.exists(ruta)) {
    md5_nou <- unname(as.character(tools::md5sum(provisional)))
    md5_actual <- unname(as.character(tools::md5sum(ruta)))
    if (!identical(md5_nou, md5_actual)) {
      stop("F013: fitxer existent diferent; no se sobreescriu: ", ruta)
    }
  } else if (!file.copy(provisional, ruta, overwrite = FALSE)) {
    stop("F013: no s'ha pogut crear el fitxer: ", ruta)
  }
  invisible(ruta)
}

ruta_control <- "metadades/control_qualitat_F013.csv"
ruta_disponibilitat <- "metadades/disponibilitat_categories_F013.csv"
ruta_notes <- "metadades/notes_qualitat_F013.md"

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  utils::write.csv(control_qualitat, ruta, row.names = FALSE,
                   fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  utils::write.csv(disponibilitat, ruta, row.names = FALSE,
                   fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F013 - DEFINITIU\n")
cat("Registres territorials-mes:", nrow(dades), "\n")
cat("Periode del TFM: 2015-2025 (132 mesos)\n")
cat("Territoris per mes: 84 (1 ciutat, 10 districtes i 73 barris)\n")
cat("Valors numerics:", sum(dades$tipus_valor == "numeric"), "\n")
cat("Valors no numerics:", sum(dades$tipus_valor != "numeric"), "\n")
cat("Zeros:", sum(dades$valor_numeric == 0, na.rm = TRUE), "\n")
cat("Negatius:", sum(dades$valor_numeric < 0, na.rm = TRUE), "\n")
cat("Valors fora de 0-100:", sum(fora_interval), "\n")
cat("Claus duplicades:", claus_duplicades, "\n")
cat("Mesos incomplets:", mesos_incomplets, "\n")
cat("MD5 originals verificats: 3 de 3\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat valors.\n")

cat("\nDAT-02.2 - DOCUMENTACIO F013\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

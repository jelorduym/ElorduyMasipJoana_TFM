# ==========================================
# DAT-02.2 - Control de qualitat de F011
# Font: Generalitat de Catalunya / INCASOL
# Mercat de lloguer a Barcelona (2015-2025)
# ==========================================

if (!file.exists("metadades/inventari_fonts.csv")) {
  stop("Executa l'script des de l'arrel del projecte del TFM.")
}
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Cal instal.lar el paquet 'readxl'.")
}

carpeta <- "dades/originals/F011"
ruta_registre <- "metadades/registre_procedencia_F011.csv"
anys_tfm <- 2015:2025

fonts <- data.frame(
  variable = c("contractes", "lloguer_mensual", "lloguer_m2", "superficie"),
  fitxer = c(
    "anual_bcn_contractes.xlsx", "anual_bcn_lloguer.xlsx",
    "anual_bcn_lloguer_m2.xlsx", "anual_bcn_sup.xlsx"
  ),
  full = c("Contractes_BCN", "Lloguer_BCN", "Lloguer_m2_BCN", "sup_BCN"),
  fila_anys = c(4L, 5L, 5L, 4L),
  fila_ciutat = c(5L, 6L, 6L, 5L),
  fila_districtes = c(8L, 9L, 9L, 8L),
  fila_barris = c(20L, 21L, 21L, 20L),
  stringsAsFactors = FALSE
)
rutes <- file.path(carpeta, fonts$fitxer)
if (!file.exists(ruta_registre) || !all(file.exists(rutes))) {
  stop("Falten originals o el registre de F011. Revisa DAT-02.1 i DAT-02.3.")
}

# 1. Procedencia: comprovar estructura i integritat dels originals.
registre <- read.csv(
  ruta_registre, stringsAsFactors = FALSE, check.names = FALSE,
  fileEncoding = "UTF-8"
)
columnes_registre <- c(
  "id_font", "variable", "fitxer", "ruta_local", "url_origen",
  "origen_descarrega", "cobertura_tfm", "mida_bytes", "md5"
)
stopifnot(
  identical(names(registre), columnes_registre),
  nrow(registre) == 4L,
  identical(registre$id_font, rep("F011", 4L)),
  identical(registre$variable, fonts$variable),
  identical(registre$fitxer, fonts$fitxer),
  identical(registre$ruta_local, rutes),
  all(registre$cobertura_tfm == "2015-2025"),
  identical(as.numeric(registre$mida_bytes), as.numeric(file.info(rutes)$size)),
  identical(registre$md5, unname(as.character(tools::md5sum(rutes))))
)

# 2. Llegir cada full sense perdre els simbols originals.
#    Els anys ocupen C:M, en ordre descendent (2025,...,2015).
#    Els nivells ciutat, districte i barri es llegeixen per separat.
llegir_font <- function(i) {
  config <- fonts[i, ]
  ruta <- rutes[i]
  if (!config$full %in% readxl::excel_sheets(ruta)) {
    stop("Full esperat no trobat a ", config$fitxer)
  }

  ultima_fila <- config$fila_barris + 72L
  full <- readxl::read_excel(
    path = ruta, sheet = config$full,
    range = sprintf("A1:M%d", ultima_fila),
    col_names = FALSE, col_types = "text", na = character()
  )
  any_observat <- suppressWarnings(as.integer(trimws(
    as.character(unlist(full[config$fila_anys, 3:13], use.names = FALSE))
  )))
  if (!identical(any_observat, 2025:2015)) {
    stop("Anys o ordre inesperats a ", config$fitxer)
  }

  extreure_ambit <- function(ambit, files, codis_esperats = NULL) {
    codis <- trimws(as.character(full[[1]][files]))
    noms <- trimws(as.character(full[[2]][files]))

    if (ambit == "ciutat") {
      if (!identical(noms, "Barcelona")) {
        stop("No s'ha identificat el total de ciutat a ", config$fitxer)
      }
      codis <- "0"
    } else if (!identical(codis, as.character(codis_esperats))) {
      stop("Codis o ordre inesperats a ", config$fitxer, " (", ambit, ")")
    }
    if (anyNA(noms) || any(!nzchar(noms))) {
      stop("Noms territorials buits a ", config$fitxer)
    }

    do.call(rbind, lapply(seq_along(any_observat), function(j) {
      data.frame(
        variable = config$variable,
        ambit = ambit,
        any = any_observat[j],
        codi = codis,
        nom = noms,
        valor_original = as.character(full[[j + 2L]][files]),
        stringsAsFactors = FALSE
      )
    }))
  }

  ciutat <- extreure_ambit("ciutat", config$fila_ciutat)
  districtes <- extreure_ambit(
    "districte", config$fila_districtes + 0:9, 1:10
  )
  barris <- extreure_ambit("barri", config$fila_barris + 0:72, 1:73)
  dades <- rbind(ciutat, districtes, barris)
  rownames(dades) <- NULL
  stopifnot(nrow(dades) == 84L * length(anys_tfm))
  dades
}

dades <- do.call(rbind, lapply(seq_len(nrow(fonts)), llegir_font))
rownames(dades) <- NULL

# 3. Classificar valors, sense atribuir significat als no publicats.
v <- trimws(dades$valor_original)
numeric_text <- !is.na(v) & grepl(
  "^[+]?[0-9]+([.,][0-9]+)?([Ee][+-]?[0-9]+)?$", v
)
valor_num <- suppressWarnings(as.numeric(gsub(",", ".", v, fixed = TRUE)))
num <- numeric_text & is.finite(valor_num)
nd <- !is.na(v) & tolower(v) == "nd"
nd_punt <- !is.na(v) & tolower(v) == "n.d."
buit <- is.na(v) | !nzchar(v)
altres <- !(num | nd | nd_punt | buit)

# Aquests camps s'afegeixen a la taula temporal, no a cap fitxer original.
dades$tipus_valor <- ifelse(
  num, "numeric", ifelse(
    nd, "nd", ifelse(nd_punt, "n.d.", ifelse(buit, "buit", "altres"))
  )
)
dades$valor_numeric <- ifelse(num, valor_num, NA_real_)
dades$num <- as.integer(num)
dades$nd <- as.integer(nd)
dades$nd_punt <- as.integer(nd_punt)
dades$buits <- as.integer(buit)
dades$altres <- as.integer(altres)
dades$zeros <- as.integer(num & valor_num == 0)
dades$negatius <- as.integer(num & valor_num < 0)

clau <- paste(dades$variable, dades$ambit, dades$codi, dades$any, sep = "|")
stopifnot(
  nrow(dades) == 4L * 84L * 11L,
  !anyDuplicated(clau),
  setequal(unique(dades$any), anys_tfm),
  all(dades$num + dades$nd + dades$nd_punt + dades$buits + dades$altres == 1L)
)

# 4. Comparar els noms dels territoris entre els quatre fitxers.
noms_territoris <- unique(dades[c("variable", "ambit", "codi", "nom")])
clau_nom <- paste(noms_territoris$ambit, noms_territoris$codi, sep = "|")
variacions_nom <- names(which(tapply(
  noms_territoris$nom, clau_nom, function(x) length(unique(x)) > 1L
)))

# 5. Resum de disponibilitat i tipus de valor per ambit i any.
resum <- aggregate(
  cbind(num, nd, nd_punt, buits, altres, zeros, negatius) ~
    variable + ambit + any,
  data = dades, FUN = sum
)
resum$registres <- with(
  resum, num + nd + nd_punt + buits + altres
)
resum <- resum[order(
  match(resum$variable, fonts$variable),
  match(resum$ambit, c("ciutat", "districte", "barri")), resum$any
), ]

per_ambit <- aggregate(
  cbind(registres, num, nd, nd_punt, buits, altres, zeros, negatius) ~
    variable + ambit,
  data = resum, FUN = sum
)
per_ambit <- per_ambit[order(
  match(per_ambit$variable, fonts$variable),
  match(per_ambit$ambit, c("ciutat", "districte", "barri"))
), ]

cat("\nDAT-02.2 - DISPONIBILITAT F011 PER VARIABLE I AMBIT\n")
print(per_ambit, row.names = FALSE)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F011 PER ANY (BARRIS)\n")
per_any_barri <- resum[resum$ambit == "barri", c(
  "variable", "any", "registres", "num", "nd", "nd_punt", "buits",
  "altres", "zeros", "negatius"
)]
print(per_any_barri, row.names = FALSE)

# 6. Relacionar cada valor no numeric amb els contractes del mateix ambit,
#    codi territorial i any. No es fan inferencies de totals per suma de preus.
contractes <- dades[dades$variable == "contractes", c(
  "ambit", "codi", "any", "valor_numeric"
)]
clau_contractes <- paste(
  contractes$ambit, contractes$codi, contractes$any, sep = "|"
)
clau_resta <- paste(dades$ambit, dades$codi, dades$any, sep = "|")
dades$nombre_contractes <- contractes$valor_numeric[
  match(clau_resta, clau_contractes)
]
stopifnot(
  !anyDuplicated(clau_contractes),
  !anyNA(dades$nombre_contractes)
)

incidencies <- dades[
  dades$variable != "contractes" & dades$tipus_valor != "numeric",
  c("variable", "any", "ambit", "codi", "nom", "tipus_valor", "nombre_contractes")
]
incidencies <- incidencies[order(
  incidencies$any,
  match(incidencies$variable, fonts$variable),
  match(incidencies$ambit, c("ciutat", "districte", "barri")),
  as.integer(incidencies$codi)
), ]
cat("\nDAT-02.2 - VALORS NO DISPONIBLES I CONTRACTES F011\n")
if (nrow(incidencies)) {
  print(incidencies, row.names = FALSE)
} else {
  cat("No s'han identificat valors no numerics.\n")
}

# Casos que mereixen revisio separada del llindar publicat de <6 contractes.
casos_6_mes <- incidencies[
  !is.na(incidencies$nombre_contractes) &
    incidencies$nombre_contractes >= 6,
]
cat("\nDAT-02.2 - NO DISPONIBLES AMB 6 CONTRACTES O MES\n")
if (nrow(casos_6_mes)) {
  print(casos_6_mes, row.names = FALSE)
} else {
  cat("Cap cas detectat.\n")
}

# 7. Contrast descriptiu dels totals de contractes: la geolocalitzacio
#    pot fer que ciutat, suma de districtes i suma de barris difereixin.
contractes_ciutat <- dades[
  dades$variable == "contractes" & dades$ambit == "ciutat",
]
contractes_districtes <- dades[
  dades$variable == "contractes" & dades$ambit == "districte",
]
contractes_barris <- dades[
  dades$variable == "contractes" & dades$ambit == "barri",
]
sumes <- data.frame(
  any = anys_tfm,
  ciutat = contractes_ciutat$valor_numeric[
    match(anys_tfm, contractes_ciutat$any)
  ],
  districtes = as.numeric(tapply(
    contractes_districtes$valor_numeric,
    factor(contractes_districtes$any, levels = anys_tfm), sum
  )),
  barris = as.numeric(tapply(
    contractes_barris$valor_numeric,
    factor(contractes_barris$any, levels = anys_tfm), sum
  ))
)
sumes$ciutat_menys_districtes <- sumes$ciutat - sumes$districtes
sumes$ciutat_menys_barris <- sumes$ciutat - sumes$barris
cat("\nDAT-02.2 - COMPARACIO TERRITORIAL DELS CONTRACTES F011\n")
print(sumes, row.names = FALSE)

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F011\n")
cat("Registres territorials-any-variable:", nrow(dades), "\n")
cat("Anys verificats: 2015-2025 (11)\n")
cat("Barris per font i any: 73; districtes: 10; ciutat: 1\n")
cat("Valors numerics:", sum(dades$num), "\n")
cat("Text 'nd':", sum(dades$nd), "\n")
cat("Text 'n.d.':", sum(dades$nd_punt), "\n")
cat("Buits i altres:", sum(dades$buits), "i", sum(dades$altres), "\n")
cat("Valors no disponibles amb >=6 contractes:", nrow(casos_6_mes), "\n")
cat("Codis territorials o anys duplicats: 0\n")
cat("Noms territorials amb variants entre fitxers:", length(variacions_nom), "\n")
if (length(variacions_nom)) {
  cat("Claus territorials amb variants:", paste(variacions_nom, collapse = "; "), "\n")
}
cat("MD5 originals verificats: 4 de 4\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial verificada; documentacio definitiva a continuacio.\n")

# 8. Validacions finals. Diferenciar absencies i anomalies territorials.
stopifnot(
  nrow(dades) == 3696L,
  nrow(resum) == 4L * 3L * 11L,
  nrow(per_ambit) == 4L * 3L,
  sum(dades$num) == 3676L,
  sum(dades$nd) == 19L,
  sum(dades$nd_punt) == 1L,
  sum(dades$buits) == 0L,
  sum(dades$altres) == 0L,
  sum(dades$zeros) == 0L,
  sum(dades$negatius) == 0L,
  nrow(incidencies) == 20L,
  nrow(casos_6_mes) == 2L,
  all(incidencies$ambit == "barri"),
  all(incidencies$nombre_contractes >= 0),
  sum(incidencies$nombre_contractes < 6) == 18L,
  !length(variacions_nom),
  all(dades$valor_numeric[dades$variable == "contractes"] %% 1 == 0),
  all(sumes$ciutat >= sumes$districtes),
  all(sumes$ciutat >= sumes$barris),
  sumes$ciutat_menys_districtes[sumes$any == 2015L] == 0,
  sumes$ciutat_menys_barris[sumes$any == 2015L] == 2585,
  all(sumes$districtes[sumes$any >= 2016L] ==
        sumes$barris[sumes$any >= 2016L]),
  all(sumes$ciutat_menys_districtes[sumes$any >= 2016L] > 0)
)

# Verificar explicitament els dos casos que NO encaixen amb el llindar <6.
stopifnot(
  all(casos_6_mes$any == 2020L),
  all(casos_6_mes$codi == "47"),
  setequal(casos_6_mes$variable, c("lloguer_m2", "superficie")),
  all(casos_6_mes$nombre_contractes == 6)
)

# 9. Preparar els resum de qualitat i la disponibilitat per categoria.
control_qualitat <- resum[c(
  "variable", "ambit", "any", "registres", "num", "nd",
  "nd_punt", "buits", "altres", "zeros", "negatius"
)]
control_qualitat$no_disponibles <-
  control_qualitat$nd + control_qualitat$nd_punt
control_qualitat$pct_numerics <- round(
  100 * control_qualitat$num / control_qualitat$registres, 2
)
rownames(control_qualitat) <- NULL

disponibilitat <- per_ambit[c(
  "variable", "ambit", "registres", "num", "nd", "nd_punt",
  "buits", "altres", "zeros", "negatius"
)]
disponibilitat$no_disponibles <-
  disponibilitat$nd + disponibilitat$nd_punt
disponibilitat$pct_numerics <- round(
  100 * disponibilitat$num / disponibilitat$registres, 2
)
disponibilitat$no_disponibles_amb_6_contractes_o_mes <- vapply(
  seq_len(nrow(disponibilitat)), function(i) {
    sum(casos_6_mes$variable == disponibilitat$variable[i] &
          casos_6_mes$ambit == disponibilitat$ambit[i])
  }, integer(1)
)
rownames(disponibilitat) <- NULL

stopifnot(
  nrow(control_qualitat) == 132L,
  nrow(disponibilitat) == 12L,
  sum(control_qualitat$registres) == 3696L,
  sum(disponibilitat$registres) == 3696L,
  sum(control_qualitat$no_disponibles) == 20L,
  sum(disponibilitat$no_disponibles) == 20L,
  sum(disponibilitat$no_disponibles_amb_6_contractes_o_mes) == 2L,
  all(control_qualitat$num + control_qualitat$no_disponibles +
        control_qualitat$buits + control_qualitat$altres ==
        control_qualitat$registres)
)

# 10. Notes de metode i incidencies amb rastre territorial i temporal.
# No imputem, no agreguem rendes mitjanes i no pressuposem que els
# totals de ciutat siguin la suma dels barris.
files_incidencies <- vapply(seq_len(nrow(incidencies)), function(i) {
  x <- incidencies[i, ]
  sprintf(
    "| %s | %d | %s | %s | %s | %d |",
    x$variable, as.integer(x$any), x$codi, x$nom, x$tipus_valor,
    as.integer(x$nombre_contractes)
  )
}, character(1))

files_contractes <- vapply(seq_len(nrow(sumes)), function(i) {
  x <- sumes[i, ]
  sprintf(
    "| %d | %d | %d | %d | %d | %d |",
    as.integer(x$any), as.integer(x$ciutat),
    as.integer(x$districtes), as.integer(x$barris),
    as.integer(x$ciutat_menys_districtes),
    as.integer(x$ciutat_menys_barris)
  )
}, character(1))

notes <- c(
  "# F011 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Font i unitats",
  "- Font: Generalitat de Catalunya / INCASOL. Mercat de lloguer a Barcelona per districtes i barris.",
  "- Quatre XLSX originals conservats a `dades/originals/F011/`: contractes, lloguer mensual, lloguer per m2 i superficie mitjana.",
  "- Cobertura TFM: 2015-2025, 11 anualitats; cada font conte Barcelona, 10 districtes i 73 barris anualment.",
  "- Unitats: nombre de contractes; EUR/mes; EUR/m2/mes; m2.",
  "- Els quatre MD5 originals es comproven contra `metadades/registre_procedencia_F011.csv`.",
  "- Els dos XLSX de lloguer tenen la capcalera d'anys a la fila 5; els de contractes i superficie, a la fila 4.",
  "",
  "## Integritat i valors no disponibles (2015-2025)",
  "- Graella completa: 3696 cel.les = 4 variables x (73 barris + 10 districtes + ciutat) x 11 anys.",
  "- Valors numerics: 3676. Valors no disponibles: 20 (19 textos `nd` i 1 text `n.d.`).",
  "- Les 20 no disponibilitats son exclusivament de barri; cap manca en districtes o ciutat.",
  "- Per variable als 73 barris: contractes 803 numerics/0 absents; lloguer mensual 794/9 `nd`; lloguer per m2 793/10 `nd`; superficie 802/1 `n.d.`.",
  "- Sense buits, altres simbols, zeros, negatius, claus duplicades ni variants dels noms territorials entre fitxers.",
  "- Dels 20 valors no disponibles, 18 tenen menys de sis contractes i dos en tenen sis.",
  "- Excepcio: Can Peguera, 2020, codi 47: lloguer per m2 = `nd` i superficie = `n.d.`, amb sis contractes; el lloguer mensual si es numeric.",
  "- La relacio entre la disponibilitat i el nombre de contractes es descriptiva: el llindar <6 no explica per si sol totes les absencies. La causa de les dues excepcions queda pendent de confirmar.",
  "- Els textos `nd` i `n.d.` es conserven com a categories diferenciades; no s'han convertit en zero ni imputat.",
  "",
  "## Diferencies territorials del nombre de contractes",
  "- El 2015, ciutat = 40623 contractes i districtes = 40623, pero barris = 38038 (diferencia ciutat-barris = 2585).",
  "- Entre 2016 i 2025, les sumes dels 10 districtes i dels 73 barris coincideixen, pero queden per sota del total de ciutat.",
  "- El total de ciutat no s'ha substituit per la suma de barris o districtes; el motiu de les diferencies i la geolocalitzacio s'han de revisar amb les metadades de la font.",
  "- Els valors mitjans de lloguer mensual, lloguer per m2 i superficie NO es poden agregar sumant barris o districtes.",
  "",
  "| Any | Ciutat | Suma districtes | Suma barris | Ciutat - districtes | Ciutat - barris |",
  "|---|---:|---:|---:|---:|---:|",
  files_contractes,
  "",
  "## Relacio de tots els valors no disponibles als barris",
  "| Variable | Any | Codi barri | Barri | Text original | Contractes |",
  "|---|---:|---:|---|---|---:|",
  files_incidencies,
  "",
  "## Limitacions i decisions pendents",
  "- Els preus de lloguer contractual son mitjanes dels contractes registrats, no el preu de tot el parc d'habitatges ni el pagat per totes les llars.",
  "- La comparabilitat temporal, la representativitat territorial i les diferencies de geolocalitzacio s'han de revisar a DAT-04.",
  "- A DAT-03 cal decidir el tractament de les 20 no disponibilitats sense imputar automaticament els valors.",
  "- A IND-01 cal prioritzar, amb justificacio, el lloguer per m2 com a possible indicador principal, conservar els preus nominals i valorar l'ajust per inflacio amb F017.",
  "- No es poden atribuir els canvis del lloguer exclusivament a gentrificacio sense contrast amb altres dimensions.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F011.csv`: 132 registres, per variable x ambit x any.",
  "- `metadades/disponibilitat_categories_F011.csv`: 12 registres, per variable x ambit.",
  "- `metadades/registre_procedencia_F011.csv`: procedencia i MD5 dels 4 originals (no modificat).",
  "- Els originals no es modifiquen. L'execucio repetida no sobreescriu metadades diferents."
)

# 11. Escriure els tres documents sense sobreescriptura silenciosa.
carpeta_metadades <- "metadades"
dir.create(carpeta_metadades, recursive = TRUE, showWarnings = FALSE)

escriu_si_no_existeix_o_coincideix <- function(ruta, crea_temporal) {
  provisional <- tempfile(pattern = "F011_documentacio_")
  on.exit(unlink(provisional), add = TRUE)
  crea_temporal(provisional)
  if (!file.exists(provisional) || file.info(provisional)$size == 0L) {
    stop("No s'ha generat correctament el fitxer temporal: ", ruta)
  }
  if (file.exists(ruta)) {
    md5_nou <- unname(as.character(tools::md5sum(provisional)))
    md5_anterior <- unname(as.character(tools::md5sum(ruta)))
    if (!identical(md5_nou, md5_anterior)) {
      stop("El document existent es diferent; no se sobreescriu: ", ruta)
    }
  } else if (!file.copy(provisional, ruta, overwrite = FALSE)) {
    stop("No s'ha pogut crear: ", ruta)
  }
  invisible(ruta)
}

ruta_control <- file.path(carpeta_metadades, "control_qualitat_F011.csv")
ruta_disponibilitat <- file.path(
  carpeta_metadades, "disponibilitat_categories_F011.csv"
)
ruta_notes <- file.path(carpeta_metadades, "notes_qualitat_F011.md")

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  write.csv(control_qualitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  write.csv(disponibilitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F011 - DEFINITIU\n")
cat("Registres territorials-any-variable:", nrow(dades), "\n")
cat("Valors numerics:", sum(dades$num), "\n")
cat("Valors 'nd':", sum(dades$nd), "\n")
cat("Valors 'n.d.':", sum(dades$nd_punt), "\n")
cat("No disponibles amb menys de 6 contractes:",
    sum(incidencies$nombre_contractes < 6), "\n")
cat("No disponibles amb 6 o mes contractes:", nrow(casos_6_mes), "\n")
cat("Diferencia ciutat-barris 2015:",
    sumes$ciutat_menys_barris[sumes$any == 2015L], "\n")
cat("Claus duplicades: 0\n")
cat("MD5 originals verificats: 4 de 4\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat valors.\n")

cat("\nDAT-02.2 - DOCUMENTACIO F011\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

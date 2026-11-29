# ============================================================================
# DAT-02.2 - Control de qualitat definitiu de F012
# F012 - Compravendes d'habitatges registrades a Barcelona (2015-2025)
# Font: Generalitat de Catalunya. Estadistica de les compravendes
# ============================================================================

# 1. Requisits i procedencia
if (!requireNamespace("readxl", quietly = TRUE)) {
  stop("Cal tenir instal.lat el paquet 'readxl'.")
}

carpeta <- file.path("dades", "originals", "F012")
ruta_registre <- file.path("metadades", "registre_procedencia_F012.csv")
if (!dir.exists(carpeta) || !file.exists(ruta_registre)) {
  stop("Falten els originals o el registre de F012. Executa DAT-02.1 i DAT-02.3.")
}

registre <- read.csv(
  ruta_registre, colClasses = "character", stringsAsFactors = FALSE,
  check.names = FALSE, fileEncoding = "UTF-8-BOM"
)
columnes_registre <- c("id_font", "any", "fitxer", "md5", "full_anual_candidat")
if (!all(columnes_registre %in% names(registre))) {
  stop("Al registre de procedencia falten columnes obligatories.")
}
registre <- registre[order(as.integer(registre$any)), , drop = FALSE]
rownames(registre) <- NULL
anys <- 2015:2025
if (nrow(registre) != 11L || !identical(as.integer(registre$any), anys) ||
    anyDuplicated(registre$any) || any(registre$id_font != "F012")) {
  stop("La relacio d'anualitats del registre de F012 no es correcta.")
}

rutes <- file.path(carpeta, registre$fitxer)
if (!all(file.exists(rutes))) stop("Falten fitxers Excel originals de F012.")
md5_actual <- unname(as.character(tools::md5sum(rutes)))
if (anyNA(md5_actual) ||
    !identical(tolower(md5_actual), tolower(registre$md5))) {
  stop("Els MD5 originals no coincideixen amb el registre de F012.")
}

# 2. Estructura esperada de les 14 variables
# Les columnes G, L i P nomes separen visualment blocs de la taula.
variables <- c(
  "compravendes_nou_lliure", "compravendes_nou_protegit",
  "compravendes_usat", "compravendes_total",
  "superficie_nou_lliure", "superficie_nou_protegit",
  "superficie_usat", "superficie_total",
  "preu_total_nou", "preu_total_usat", "preu_total_total",
  "preu_m2_nou", "preu_m2_usat", "preu_m2_total"
)
columnes <- c(3L, 4L, 5L, 6L, 8L, 9L, 10L, 11L,
              13L, 14L, 15L, 17L, 18L, 19L)
stopifnot(length(variables) == 14L, length(columnes) == 14L)

# Convertir nom i valor a text conservant els simbols publicats.
neteja <- function(x) {
  y <- trimws(as.character(x))
  y[is.na(y)] <- ""
  y
}

classifica <- function(x) {
  y <- tolower(neteja(x))
  z <- gsub("[[:space:]]", "", y)
  num <- grepl("^[+-]?[0-9]+([.,][0-9]+)?([eE][+-]?[0-9]+)?$", z)
  ifelse(z == "", "buit",
         ifelse(z == "nd", "nd",
                ifelse(z %in% c("n.d.", "n.d"), "n.d.",
                       ifelse(z == "..", "..",
                              ifelse(z == "-", "-",
                                     ifelse(num, "numeric", "altre"))))))
}

numero <- function(x) {
  x <- neteja(x)
  out <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  out
}

# 3. Lectura i extraccio territorial de cada any
llistes <- vector("list", length(anys))
resums <- vector("list", length(anys))
capcaleres <- vector("list", length(anys))

for (i in seq_along(anys)) {
  any <- anys[i]
  ruta <- rutes[i]
  full <- registre$full_anual_candidat[i]
  fulls <- readxl::excel_sheets(ruta)
  if (!(full %in% fulls)) {
    stop(sprintf("F012 %d: el full '%s' no existeix.", any, full))
  }

  # Rang fix de lectura per preservar posicions, incloses les cel.les buides.
  # No altera el llibre original. A:S conte les 14 variables i separadors.
  t <- as.matrix(readxl::read_excel(
    path = ruta, sheet = full, range = "A1:S160",
    col_names = FALSE, col_types = "text", na = character(),
    .name_repair = "minimal"
  ))
  if (ncol(t) != 19L) stop(sprintf("F012 %d: no s'han llegit 19 columnes.", any))

  col_a <- neteja(t[, 1L])
  col_b <- neteja(t[, 2L])

  fila_distr <- which(grepl("^districtes municipals$", col_b, ignore.case = TRUE) |
                        grepl("^districtes municipals$", col_a, ignore.case = TRUE))
  fila_barris <- which(grepl("^barris( municipals)?$", col_b, ignore.case = TRUE) |
                         grepl("^barris( municipals)?$", col_a, ignore.case = TRUE))
  if (length(fila_distr) != 1L || length(fila_barris) != 1L ||
      fila_barris <= fila_distr) {
    stop(sprintf(
      "F012 %d: no es localitzen clarament els blocs de districtes i barris.",
      any
    ))
  }
  fila_ciutat <- which(grepl("^Barcelona\\*?$", col_b, ignore.case = TRUE) &
                         seq_len(nrow(t)) < fila_distr)
  if (length(fila_ciutat) != 1L) {
    stop(sprintf("F012 %d: no es localitza una sola fila de ciutat.", any))
  }

  codis <- suppressWarnings(as.integer(col_a))
  files_distr <- which(seq_len(nrow(t)) > fila_distr &
                         seq_len(nrow(t)) < fila_barris &
                         !is.na(codis) & codis %in% 1:10)
  files_barris <- which(seq_len(nrow(t)) > fila_barris &
                          !is.na(codis) & codis %in% 1:73)
  if (length(files_distr) != 10L ||
      length(files_barris) != 73L ||
      !setequal(codis[files_distr], 1:10) ||
      !setequal(codis[files_barris], 1:73) ||
      anyDuplicated(codis[files_distr]) ||
      anyDuplicated(codis[files_barris])) {
    stop(sprintf(
      "F012 %d: la cobertura o unicitat dels 10 districtes / 73 barris falla.",
      any
    ))
  }

  files_ambit <- c(fila_ciutat, files_distr, files_barris)
  ambits <- c("ciutat", rep("districte", 10L), rep("barri", 73L))
  codis_ambit <- c(0L, codis[files_distr], codis[files_barris])
  noms_ambit <- col_b[files_ambit]

  # Validacio del periode del full: es mostra literalment per revisar-lo.
  primers <- neteja(c(t[1:6, 1], t[1:6, 2]))
  per <- primers[grepl("per[ií]ode", primers, ignore.case = TRUE)]
  periode <- if (length(per)) paste(unique(per), collapse = " | ") else "NO DETECTAT"
  periode_conte_any <- grepl(as.character(any), periode, fixed = TRUE)

  # Mostra de capcaleres per detectar canvis d'ordre entre anualitats.
  files_caps <- which(tolower(col_a) == "codi" & seq_len(nrow(t)) < fila_distr)
  if (!length(files_caps)) {
    stop(sprintf("F012 %d: falta la fila de capcaleres amb 'Codi'.", any))
  }
  fc <- files_caps[1L]
  capcaleres[[i]] <- data.frame(
    any = any, full = full, fila = fc,
    columnes_E_F_R = paste(neteja(t[fc, c(5, 6, 18)]), collapse = " | "),
    periode = periode, periode_conte_any = periode_conte_any,
    stringsAsFactors = FALSE
  )

  # Una fila per any, ambit territorial i variable, en format llarg.
  files_any <- vector("list", length(variables))
  for (j in seq_along(variables)) {
    originals <- neteja(t[files_ambit, columnes[j]])
    files_any[[j]] <- data.frame(
      any = rep(any, length(files_ambit)),
      ambit = ambits,
      codi = codis_ambit,
      nom = noms_ambit,
      variable = rep(variables[j], length(files_ambit)),
      valor_original = originals,
      tipus_valor = classifica(originals),
      valor_numeric = numero(originals),
      stringsAsFactors = FALSE
    )
  }
  llarg <- do.call(rbind, files_any)
  rownames(llarg) <- NULL
  llistes[[i]] <- llarg

  resums[[i]] <- data.frame(
    any = any, full = full, periode_verificat_any = periode_conte_any,
    ciutat = sum(ambits == "ciutat"),
    districtes = sum(ambits == "districte"),
    barris = sum(ambits == "barri"),
    registres = nrow(llarg),
    numerics = sum(llarg$tipus_valor == "numeric"),
    nd = sum(llarg$tipus_valor == "nd"),
    nd_punt = sum(llarg$tipus_valor == "n.d."),
    dos_punts = sum(llarg$tipus_valor == ".."),
    guions = sum(llarg$tipus_valor == "-"),
    buits = sum(llarg$tipus_valor == "buit"),
    altres = sum(llarg$tipus_valor == "altre"),
    zeros = sum(llarg$tipus_valor == "numeric" &
                  !is.na(llarg$valor_numeric) & llarg$valor_numeric == 0),
    stringsAsFactors = FALSE
  )
}

# 4. Resums de disponibilitat i consistencia
dades <- do.call(rbind, llistes)
rownames(dades) <- NULL
resum_any <- do.call(rbind, resums)
capcaleres <- do.call(rbind, capcaleres)

clau <- paste(dades$any, dades$ambit, dades$codi, dades$variable, sep = "|")
duplicats <- sum(duplicated(clau))

nivells <- c("numeric", "nd", "n.d.", "..", "-", "buit", "altre")
comptes <- as.data.frame(table(
  variable = dades$variable,
  ambit = dades$ambit,
  tipus_valor = factor(dades$tipus_valor, levels = nivells)
), stringsAsFactors = FALSE)
comptes <- comptes[comptes$Freq > 0L, , drop = FALSE]

# Les sumes es comproven nomes per als recomptes, no per als preus mitjans.
extreu <- function(any, ambit, variable) {
  x <- dades$valor_numeric[
    dades$any == any & dades$ambit == ambit & dades$variable == variable
  ]
  if (anyNA(x)) return(NA_real_)
  sum(x)
}
comparacio <- lapply(anys, function(a) {
  ciutat <- extreu(a, "ciutat", "compravendes_total")
  districtes <- extreu(a, "districte", "compravendes_total")
  barris <- extreu(a, "barri", "compravendes_total")
  data.frame(
    any = a, ciutat = ciutat, districtes = districtes, barris = barris,
    ciutat_menys_districtes = ciutat - districtes,
    ciutat_menys_barris = ciutat - barris,
    stringsAsFactors = FALSE
  )
})
comparacio <- do.call(rbind, comparacio)

# Detall de zeros en el preu de l'habitatge usat, relacionats amb operacions.
preus <- dades[dades$variable == "preu_m2_usat",
               c("any", "ambit", "codi", "nom", "tipus_valor", "valor_numeric")]
names(preus)[6] <- "preu_m2_usat"
operacions <- dades[dades$variable == "compravendes_usat",
                    c("any", "ambit", "codi", "valor_numeric")]
names(operacions)[4] <- "compravendes_usat"
detall_preu <- merge(preus, operacions,
                     by = c("any", "ambit", "codi"), all.x = TRUE)
zeros_preu <- detall_preu[detall_preu$tipus_valor == "numeric" &
                            !is.na(detall_preu$preu_m2_usat) &
                            detall_preu$preu_m2_usat == 0,
                          c("any", "ambit", "codi", "nom",
                            "compravendes_usat", "preu_m2_usat")]
zeros_preu <- zeros_preu[order(zeros_preu$any, zeros_preu$ambit,
                               zeros_preu$codi), , drop = FALSE]

# Comprovacio de la suma per tipus de compravenda a cada territori i any.
compravendes <- dades[dades$variable %in% c(
  "compravendes_nou_lliure", "compravendes_nou_protegit",
  "compravendes_usat", "compravendes_total"
), ]
format_ample <- reshape(
  compravendes[, c("any", "ambit", "codi", "variable", "valor_numeric")],
  idvar = c("any", "ambit", "codi"), timevar = "variable",
  direction = "wide"
)
cols <- paste0("valor_numeric.", c(
  "compravendes_nou_lliure", "compravendes_nou_protegit",
  "compravendes_usat", "compravendes_total"
))
valids <- complete.cases(format_ample[, cols, drop = FALSE])
diferencia <- format_ample[[cols[1]]] + format_ample[[cols[2]]] +
  format_ample[[cols[3]]] - format_ample[[cols[4]]]
incoherents <- sum(valids & diferencia != 0, na.rm = TRUE)

# 5. Sortides diagnostics
cat("\nDAT-02.2 - PERIODES I CAPCALERES F012\n")
print(capcaleres, row.names = FALSE)
cat("\nDAT-02.2 - CONTROL DE QUALITAT F012 PER ANY\n")
print(resum_any, row.names = FALSE)
cat("\nDAT-02.2 - DISPONIBILITAT F012 PER VARIABLE I AMBIT\n")
print(comptes, row.names = FALSE)
cat("\nDAT-02.2 - PREU M2 HABITATGE USAT IGUAL A ZERO\n")
if (nrow(zeros_preu)) {
  print(zeros_preu, row.names = FALSE)
} else {
  cat("No s'han detectat valors zero en aquest indicador.\n")
}
cat("\nDAT-02.2 - COMPARACIO TERRITORIAL DE COMPRAVENDES F012\n")
print(comparacio, row.names = FALSE)
cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F012\n")
cat("Registres territorials-any-variable:", nrow(dades), "\n")
cat("Anys:", min(anys), "-", max(anys), "\n")
cat("Fulls amb periode que inclou l'any:", sum(resum_any$periode_verificat_any), "de 11\n")
cat("Nombres de districtes per any: 10; barris per any: 73\n")
cat("Valors numerics:", sum(dades$tipus_valor == "numeric"), "\n")
cat("Valors 'nd':", sum(dades$tipus_valor == "nd"), "\n")
cat("Valors 'n.d.':", sum(dades$tipus_valor == "n.d."), "\n")
cat("Valors zero publicats:", sum(dades$tipus_valor == "numeric" &
                                    !is.na(dades$valor_numeric) &
                                    dades$valor_numeric == 0), "\n")
cat("Preus per m2 usat iguals a zero:", nrow(zeros_preu), "\n")
cat("Claus duplicades:", duplicats, "\n")
cat("Diferencies internes dels recomptes C+D+E versus F:", incoherents, "\n")
cat("MD5 originals verificats:", length(rutes), "de 11\n")
cat("Registre de procedencia modificat: NO\n")
cat("Diagnosi inicial comprovada; es preparen les metadades definitives.\n")

# 6. Validacions definitives de la font
# El 2024 i el 2025 el periode es publica com gener-desembre en lloc d'Any.
periode_anual <- vapply(seq_len(nrow(capcaleres)), function(i) {
  p <- capcaleres$periode[i]
  a <- capcaleres$any[i]
  any_explicat <- grepl(paste0("\\bAny[[:space:]]+", a, "\\b"),
                        p, ignore.case = TRUE)
  gener_desembre <- grepl("gener", p, ignore.case = TRUE) &&
    grepl("desembre", p, ignore.case = TRUE) &&
    grepl(as.character(a), p, fixed = TRUE)
  any_explicat || gener_desembre
}, logical(1))

# La fila de capcaleres comprova l'ordre de les columnes emprades.
capcaleres_esperades <- "Habitatge usat | Total | Habitatge usat"

# Preservar els zeros originals: a un preu mitja 0 no se li pressuposa
# un significat economic ni se'l recodifica com a NA en aquesta fase.
zeros_numerics <- dades$tipus_valor == "numeric" &
  !is.na(dades$valor_numeric) & dades$valor_numeric == 0
valors_no_disponibles <- dades$tipus_valor %in% c("nd", "n.d.")

stopifnot(
  nrow(dades) == 12936L,
  nrow(resum_any) == 11L,
  all(resum_any$ciutat == 1L),
  all(resum_any$districtes == 10L),
  all(resum_any$barris == 73L),
  all(resum_any$registres == 1176L),
  all(capcaleres$periode_conte_any),
  all(periode_anual),
  all(capcaleres$columnes_E_F_R == capcaleres_esperades),
  length(unique(dades$variable)) == 14L,
  sum(dades$tipus_valor == "numeric") == 12908L,
  sum(dades$tipus_valor == "n.d.") == 28L,
  sum(dades$tipus_valor == "nd") == 0L,
  sum(dades$tipus_valor == "..") == 0L,
  sum(dades$tipus_valor == "-") == 0L,
  sum(dades$tipus_valor %in% c("buit", "altre")) == 0L,
  all(!is.na(dades$valor_numeric[dades$tipus_valor == "numeric"])),
  all(dades$valor_numeric[dades$tipus_valor == "numeric"] >= 0),
  sum(zeros_numerics) == 2384L,
  sum(valors_no_disponibles) == 28L,
  all(dades$any[valors_no_disponibles] == 2025L),
  all(dades$ambit[valors_no_disponibles] == "barri"),
  nrow(zeros_preu) == 18L,
  all(zeros_preu$ambit == "barri"),
  sum(zeros_preu$compravendes_usat > 0) == 15L,
  sum(zeros_preu$compravendes_usat >= 6) == 6L,
  sum(duplicated(clau)) == 0L,
  incoherents == 0L,
  all(comparacio$districtes == comparacio$barris),
  all(comparacio$ciutat > comparacio$barris),
  comparacio$ciutat_menys_barris[comparacio$any == 2015L] == 223,
  comparacio$ciutat_menys_barris[comparacio$any == 2025L] == 91
)

# 7. Dades de control per variable, ambit i anualitat
# Control detallat: 14 variables x 3 ambits x 11 anys = 462 registres.
grups <- unique(dades[, c("any", "ambit", "variable")])
grups <- grups[order(grups$any,
                     match(grups$ambit, c("ciutat", "districte", "barri")),
                     match(grups$variable, variables)), , drop = FALSE]

control_qualitat <- do.call(rbind, lapply(seq_len(nrow(grups)), function(i) {
  g <- grups[i, ]
  x <- dades[dades$any == g$any & dades$ambit == g$ambit &
               dades$variable == g$variable, , drop = FALSE]
  tip <- x$tipus_valor
  v <- x$valor_numeric
  data.frame(
    any = as.integer(g$any), ambit = g$ambit, variable = g$variable,
    registres = nrow(x), numerics = sum(tip == "numeric"),
    nd = sum(tip == "nd"), nd_punt = sum(tip == "n.d."),
    dos_punts = sum(tip == ".."), guions = sum(tip == "-"),
    buits = sum(tip == "buit"), altres = sum(tip == "altre"),
    zeros = sum(tip == "numeric" & !is.na(v) & v == 0),
    negatius = sum(tip == "numeric" & !is.na(v) & v < 0),
    stringsAsFactors = FALSE
  )
}))
rownames(control_qualitat) <- NULL
control_qualitat$no_disponibles <-
  control_qualitat$nd + control_qualitat$nd_punt
control_qualitat$pct_numerics <- round(
  100 * control_qualitat$numerics / control_qualitat$registres, 2
)

# Resum de disponibilitat: 14 variables x 3 ambits = 42 registres.
grup_dispon <- unique(control_qualitat[, c("variable", "ambit")])
grup_dispon <- grup_dispon[
  order(match(grup_dispon$variable, variables),
        match(grup_dispon$ambit, c("ciutat", "districte", "barri"))),
  , drop = FALSE
]
columnes_suma <- c(
  "registres", "numerics", "nd", "nd_punt", "dos_punts",
  "guions", "buits", "altres", "zeros", "negatius", "no_disponibles"
)
disponibilitat <- do.call(rbind, lapply(seq_len(nrow(grup_dispon)), function(i) {
  g <- grup_dispon[i, ]
  x <- control_qualitat[
    control_qualitat$variable == g$variable & control_qualitat$ambit == g$ambit,
    columnes_suma, drop = FALSE
  ]
  data.frame(variable = g$variable, ambit = g$ambit,
             as.list(colSums(x)), stringsAsFactors = FALSE,
             check.names = FALSE)
}))
rownames(disponibilitat) <- NULL
disponibilitat$pct_numerics <- round(
  100 * disponibilitat$numerics / disponibilitat$registres, 2
)

stopifnot(
  nrow(control_qualitat) == 462L,
  nrow(disponibilitat) == 42L,
  sum(control_qualitat$registres) == 12936L,
  sum(disponibilitat$registres) == 12936L,
  sum(control_qualitat$numerics) == 12908L,
  sum(disponibilitat$numerics) == 12908L,
  sum(control_qualitat$no_disponibles) == 28L,
  sum(disponibilitat$no_disponibles) == 28L,
  sum(control_qualitat$zeros) == 2384L,
  all(control_qualitat$numerics + control_qualitat$no_disponibles +
        control_qualitat$dos_punts + control_qualitat$guions +
        control_qualitat$buits + control_qualitat$altres ==
        control_qualitat$registres)
)

# 8. Detall de valors n.d. amb compravendes de les tipologies corresponents
no_disponibles <- dades[valors_no_disponibles, c(
  "any", "ambit", "codi", "nom", "variable", "valor_original"
)]
no_disponibles <- no_disponibles[
  order(no_disponibles$any, no_disponibles$codi,
        match(no_disponibles$variable, variables)), , drop = FALSE
]

extreu_recompte <- function(variable, desti) {
  font <- dades[dades$variable == variable,
                c("any", "ambit", "codi", "valor_numeric")]
  key <- function(z) paste(z$any, z$ambit, z$codi, sep = "|")
  desti[[variable]] <- font$valor_numeric[match(key(desti), key(font))]
  desti
}
no_disponibles <- extreu_recompte("compravendes_usat", no_disponibles)
no_disponibles <- extreu_recompte("compravendes_nou_lliure", no_disponibles)
no_disponibles <- extreu_recompte("compravendes_nou_protegit", no_disponibles)
stopifnot(nrow(no_disponibles) == 28L, !anyNA(no_disponibles[, 7:9]))

# 9. Notes metodologiques amb detall complet de les incidencies
files_territori <- vapply(seq_len(nrow(comparacio)), function(i) {
  x <- comparacio[i, ]
  sprintf("| %d | %d | %d | %d | %d | %d |",
          x$any, x$ciutat, x$districtes, x$barris,
          x$ciutat_menys_districtes, x$ciutat_menys_barris)
}, character(1))
files_nd <- vapply(seq_len(nrow(no_disponibles)), function(i) {
  x <- no_disponibles[i, ]
  sprintf("| %d | %s | %s | %s | %s | %d | %d | %d |",
          x$any, x$codi, x$nom, x$variable, x$valor_original,
          as.integer(x$compravendes_usat),
          as.integer(x$compravendes_nou_lliure),
          as.integer(x$compravendes_nou_protegit))
}, character(1))
files_zeros <- vapply(seq_len(nrow(zeros_preu)), function(i) {
  x <- zeros_preu[i, ]
  sprintf("| %d | %s | %s | %d | %s |",
          x$any, x$codi, x$nom,
          as.integer(x$compravendes_usat),
          format(x$preu_m2_usat, scientific = FALSE))
}, character(1))
files_nd_resum <- vapply(seq_len(nrow(disponibilitat)), function(i) {
  x <- disponibilitat[i, ]
  if (x$no_disponibles == 0) return(NA_character_)
  sprintf("| %s | %s | %d | %d | %d |",
          x$variable, x$ambit, x$numerics,
          x$no_disponibles, x$zeros)
}, character(1))
files_nd_resum <- files_nd_resum[!is.na(files_nd_resum)]

notes <- c(
  "# F012 - Notes del control de qualitat (DAT-02.2)",
  "",
  "## Font, cobertura i fulls anuals",
  "- Font: Generalitat de Catalunya. Estadistica de les compravendes d'habitatges registrades i el preu de venda a Barcelona.",
  "- 11 originals a `dades/originals/F012/`: 4 XLS i 7 XLSX, anualitats 2015-2025.",
  "- Fulls anuals: `4t15_acum` a `4t24_acum` i full `2025` en l'Excel de 2025.",
  "- Periode del full verificat: `Any 2015` a `Any 2023`, `Gener - desembre 2024`, `gener 2025 -desembre 2025`.",
  "- Cada any conte ciutat (1), 10 districtes i 73 barris, amb les 14 variables analitzades.",
  "- Els 11 MD5 originals coincideixen amb `metadades/registre_procedencia_F012.csv`.",
  "- La validacio de la capcalera comprova E=`Habitatge usat`, F=`Total` i R=`Habitatge usat` als 11 fulls.",
  "",
  "## Integritat, valors no disponibles i zeros",
  "- 12936 cel.les territorials-any-variable (11 x 84 x 14): 12908 numeriques i 28 `n.d.`.",
  "- Les 28 `n.d.` es concentren exclusivament en barris de 2025 i variables de preu; no hi ha `nd`, `..`, guions, buits ni altres simbols.",
  "- Els 28 casos provenen de sis combinacions de variable amb no disponibilitat: 11 en preu total nou, 11 en preu per m2 nou, 1 en preu total general, 1 en preu per m2 general, 2 en preu total usat i 2 en preu per m2 usat.",
  "- Zeros numerics originals en totes les variables: 2384. Els zeros NO es recodifiquen automaticament a `NA` ni s'imputen.",
  "- Entre els zeros, 18 corresponen al preu per m2 de l'habitatge usat a escala de barri. En 15 d'aquests casos hi ha una o mes compravendes d'habitatge usat, i en 6 hi ha almenys sis operacions.",
  "- Un preu per m2 igual a zero amb compravendes positives no es pot interpretar com un preu real de zero euros sense validacio metodologica.",
  "- No hi ha claus any-ambit-codi-variable duplicades ni discrepancies en la identitat compravendes nou lliure + nou protegit + usat = total.",
  "",
  "## Disponibilitat de preus per variable i ambit (2015-2025)",
  "| Variable | Ambit | Numerics | n.d. | Zeros numerics |",
  "|---|---|---:|---:|---:|",
  files_nd_resum,
  "",
  "## Diferencies entre totals territorials de compravendes",
  "- Les sumes de districtes i de barris coincideixen entre si cada any, pero son inferiors al total publicat per a la ciutat.",
  "- El 2015 la diferencia entre ciutat i suma de barris es 223 operacions; el 2025 es 91 operacions.",
  "- La discrepancia territorial es compatible amb l'existencia d'operacions no assignades territorialment, pero no se'n confirma aqui la causa per a cada any.",
  "- Els recomptes d'operacions es poden sumar per descriure cobertura; no se sumen mitjanes de preu ni de superficie.",
  "",
  "| Any | Ciutat | Suma districtes | Suma barris | Ciutat - districtes | Ciutat - barris |",
  "|---|---:|---:|---:|---:|---:|",
  files_territori,
  "",
  "## Relacio dels 28 valors no disponibles (2025)",
  "| Any | Codi barri | Barri | Variable | Valor | C. usat | C. nou lliure | C. nou protegit |",
  "|---|---:|---|---|---|---:|---:|---:|",
  files_nd,
  "",
  "## Relacio dels 18 zeros al preu per m2 de l'habitatge usat",
  "| Any | Codi barri | Barri | Compravendes usat | Preu per m2 publicat |",
  "|---|---:|---|---:|---:|",
  files_zeros,
  "",
  "## Limitacions i decisions pendents",
  "- DAT-03: separar els zeros de preu potencialment no interpretables dels zeros de recomptes; definir criteris de disponibilitat sense tractar els `n.d.` com a zeros.",
  "- DAT-04: verificar comparabilitat temporal dels 14 indicadors i estabilitat territorial dels barris; revisar les diferencies per geolocalitzacio.",
  "- IND-01: prioritzar provisionalment el preu de l'habitatge usat per m2 construit i valorar l'ajust per inflacio mitjancant F017, mantenint valors nominals i reals separats.",
  "- No deduir desplacament involuntari ni gentrificacio a partir de preus i compravendes sense contrast amb les altres dimensions.",
  "- La llicencia de reutilitzacio d'aquests fitxers queda pendent de verificacio documental.",
  "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F012.csv`: 462 files (14 variables x 3 ambits x 11 anys).",
  "- `metadades/disponibilitat_categories_F012.csv`: 42 files (14 variables x 3 ambits).",
  "- `metadades/registre_procedencia_F012.csv`: URL i MD5 dels 11 originals, sense modificacions.",
  "- Els originals i el registre no es modifiquen; l'execucio repetida no sobreescriu documentacio diferent."
)

# 10. Crear fitxers de metadades sense sobreescriptures silencioses
dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
escriu_si_no_existeix_o_coincideix <- function(ruta, crea_temporal) {
  provisional <- tempfile(pattern = "F012_documentacio_")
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

ruta_control <- file.path("metadades", "control_qualitat_F012.csv")
ruta_disponibilitat <- file.path("metadades", "disponibilitat_categories_F012.csv")
ruta_notes <- file.path("metadades", "notes_qualitat_F012.md")

escriu_si_no_existeix_o_coincideix(ruta_control, function(ruta) {
  write.csv(control_qualitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_disponibilitat, function(ruta) {
  write.csv(disponibilitat, ruta, row.names = FALSE, fileEncoding = "UTF-8")
})
escriu_si_no_existeix_o_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

cat("\nDAT-02.2 - RESUM DE COMPROVACIONS F012 - DEFINITIU\n")
cat("Registres territorials-any-variable:", nrow(dades), "\n")
cat("Anys:", min(anys), "-", max(anys), "\n")
cat("Fulls anuals verificats:", sum(periode_anual), "de", length(anys), "\n")
cat("Barris per any: 73; districtes per any: 10; ciutat: 1\n")
cat("Valors numerics:", sum(dades$tipus_valor == "numeric"), "\n")
cat("Valors 'n.d.':", sum(dades$tipus_valor == "n.d."), "\n")
cat("Valors zero publicats:", sum(zeros_numerics), "\n")
cat("Preus per m2 usat iguals a zero:", nrow(zeros_preu), "\n")
cat("D'aquests, amb compravendes usat positives:",
    sum(zeros_preu$compravendes_usat > 0), "\n")
cat("D'aquests, amb sis compravendes usat o mes:",
    sum(zeros_preu$compravendes_usat >= 6), "\n")
cat("Claus duplicades:", duplicats, "\n")
cat("Diferencies internes dels recomptes:", incoherents, "\n")
cat("Diferencia ciutat-barris 2015:",
    comparacio$ciutat_menys_barris[comparacio$any == 2015], "\n")
cat("Diferencia ciutat-barris 2025:",
    comparacio$ciutat_menys_barris[comparacio$any == 2025], "\n")
cat("MD5 originals verificats:", length(rutes), "de 11\n")
cat("Registre de procedencia modificat: NO\n")
cat("No s'han imputat valors.\n")

cat("\nDAT-02.2 - DOCUMENTACIO F012\n")
cat("Control de qualitat:", ruta_control, "\n")
cat("Disponibilitat per categoria:", ruta_disponibilitat, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades correctament.\n")

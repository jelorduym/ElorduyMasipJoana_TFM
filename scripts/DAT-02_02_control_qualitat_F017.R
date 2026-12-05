# ==========================================
# DAT-02.2 - Control de qualitat de F017
# Font: INE - IPC provincial, mitjanes anuals (taula 76154)
# Periode del TFM: 2015-2025
# ==========================================

ruta <- "dades/originals/F017/76154.csv"
ruta_registre <- "metadades/registre_procedencia_F017.csv"
anys_tfm <- 2015:2025
columnes <- c(
  "Provincias", "Grupos ECOICOP ver.2", "Tipo de dato", "Periodo", "Total"
)

# 1. Verificar la procedencia i la integritat de l'original
stopifnot(file.exists(ruta), file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  na.strings = character(), check.names = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == 1L,
  identical(registre$id_font, "F017"),
  identical(registre$taula_ine, "76154"),
  identical(registre$fitxer, "76154.csv"),
  identical(registre$ruta_local, ruta),
  identical(registre$url,
            "https://www.ine.es/jaxiT3/files/t/csv_bdsc/76154.csv"),
  identical(tolower(registre$md5),
            tolower(unname(as.character(tools::md5sum(ruta)))))
)

# 2. Llegir el CSV original com a text (coma decimal i codificacio INE)
connexio <- file(ruta, open = "rb")
bom <- readBin(connexio, what = "raw", n = 3L)
close(connexio)
codificacio <- if (identical(bom, as.raw(c(239, 187, 191)))) {
  "UTF-8-BOM"
} else {
  "latin1"
}

d <- read.csv2(
  ruta, colClasses = "character", fileEncoding = codificacio,
  na.strings = character(), check.names = FALSE,
  stringsAsFactors = FALSE
)
stopifnot(nrow(d) > 0L, identical(names(d), columnes))

# No es modifiquen les dades originals: les variables seguents son diagnostics.
buit <- function(x) is.na(x) | trimws(x) == ""
claus <- columnes[1:4]
claus_buides <- Reduce(`|`, lapply(d[claus], buit))
claus_duplicades <- duplicated(d[claus])

stopifnot(
  !any(buit(d$Periodo)),
  all(grepl("^[0-9]{4}$", trimws(d$Periodo)))
)
anys <- sort(unique(as.integer(trimws(d$Periodo))))
periode_cobert <- all(anys_tfm %in% anys)

# Formats admesos: coma decimal, punts de milers i enters; simbols separats.
valors <- trimws(d$Total)
valors[is.na(valors)] <- ""
numerics <- grepl(
  "^[+-]?([0-9]+|[0-9]{1,3}(\\.[0-9]{3})+)(,[0-9]+)?$",
  valors
)
dos_punts <- valors == ".."
guions <- valors == "-"
buits <- valors == ""
altres <- !(numerics | dos_punts | guions | buits)

# 3. Identificar la provincia i els tipus de dades sense confondre series.
normalitzar <- function(x) {
  x <- iconv(enc2utf8(x), to = "ASCII//TRANSLIT", sub = "")
  tolower(gsub("[[:space:]]+", " ", trimws(x)))
}
provincies <- sort(unique(trimws(d$Provincias)))
candidates <- provincies[grepl(
  "(^|[[:space:]])Barcelona$", provincies, ignore.case = TRUE
)]
if (length(candidates) != 1L) {
  stop("No es pot identificar univocament la provincia de Barcelona: ",
       paste(candidates, collapse = "; "))
}
provincia_barcelona <- candidates
es_barcelona <- trimws(d$Provincias) == provincia_barcelona
es_general <- normalitzar(d[["Grupos ECOICOP ver.2"]]) == "indice general"
es_mitjana <- normalitzar(d[["Tipo de dato"]]) == "media anual"

if (!any(es_general) || !any(es_mitjana)) {
  stop(
    "No s'han identificat les etiquetes 'Indice general' i 'Media anual'. ",
    "Reviseu les categories de les columnes Grupos ECOICOP ver.2 i Tipo de dato."
  )
}
serie <- es_barcelona & es_general & es_mitjana

# 4. Control anual de l'original complet i de la provincia de Barcelona.
comprovar_any <- function(any) {
  i <- which(as.integer(d$Periodo) == any)
  ib <- i[es_barcelona[i]]
  ig <- i[serie[i]]
  data.frame(
    any = any,
    registres = length(i),
    provincies_observades = length(unique(d$Provincias[i])),
    grups_observats = length(unique(d[["Grupos ECOICOP ver.2"]][i])),
    tipus_dada_observats = length(unique(d[["Tipo de dato"]][i])),
    valors_numerics = sum(numerics[i]),
    valors_dos_punts = sum(dos_punts[i]),
    valors_guio = sum(guions[i]),
    valors_buits = sum(buits[i]),
    altres_no_numerics = sum(altres[i]),
    claus_buides = sum(claus_buides[i]),
    claus_duplicades = sum(claus_duplicades[i]),
    registres_barcelona = length(ib),
    valors_numerics_barcelona = sum(numerics[ib]),
    valors_buits_barcelona = sum(buits[ib]),
    registres_index_general_media_barcelona = length(ig),
    index_general_media_numeric = sum(numerics[ig]),
    stringsAsFactors = FALSE
  )
}
qualitat <- do.call(rbind, lapply(anys, comprovar_any))
rownames(qualitat) <- NULL
stopifnot(
  sum(qualitat$registres) == nrow(d),
  all(with(qualitat, registres == valors_numerics + valors_dos_punts +
             valors_guio + valors_buits + altres_no_numerics))
)

# Diagnosticar els onze valors de la serie objectiu, sense crear indicadors.
comprovar_ipc <- function(any) {
  i <- which(serie & d$Periodo == as.character(any))
  data.frame(
    any = any,
    registres = length(i),
    valor_original = if (length(i) == 1L) valors[i] else "",
    format_numeric = length(i) == 1L && numerics[i],
    stringsAsFactors = FALSE
  )
}
ipc <- do.call(rbind, lapply(anys_tfm, comprovar_ipc))
rownames(ipc) <- NULL

cat("\nDAT-02.2 - CONTROL DE QUALITAT F017\n")
print(qualitat, row.names = FALSE)
cat("\nANYS OBSERVATS:", paste(anys, collapse = ", "), "\n")
cat("Periode 2015-2025 cobert:", periode_cobert, "\n")
cat("Provincia Barcelona identificada com:", provincia_barcelona, "\n")
cat("Codificacio de lectura:", codificacio, "\n")
cat("\nSERIE: INDEX GENERAL / MEDIA ANUAL / BARCELONA\n")
print(ipc, row.names = FALSE)

if (!periode_cobert || any(ipc$registres != 1L) ||
    !all(ipc$format_numeric)) {
  stop("La serie de l'IPC general de Barcelona no cobreix ",
       "2015-2025 amb una unica observacio numerica per any. ",
       "Reviseu la sortida anterior abans de continuar.")
}

# 5. Documentar categories disponibles, sense harmonitzar-les.
comptar_categories <- function(camp) {
  taula <- as.data.frame(
    table(d[[camp]], useNA = "ifany"), stringsAsFactors = FALSE
  )
  data.frame(
    variable = camp,
    categoria = as.character(taula[[1]]),
    registres = as.integer(taula[[2]]),
    stringsAsFactors = FALSE
  )
}
categories <- do.call(rbind, lapply(columnes[1:3], comptar_categories))
rownames(categories) <- NULL

# 6. Desar els resultats una sola vegada; comprovar els existents.
dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F017.csv"
ruta_categories <- "metadades/categories_F017.csv"
ruta_notes <- "metadades/notes_qualitat_F017.md"

escriure_csv <- function(dades, desti) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  write.csv(dades, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(desti)) {
    stopifnot(identical(
      readLines(desti, encoding = "UTF-8", warn = FALSE),
      readLines(tmp, encoding = "UTF-8", warn = FALSE)
    ))
  } else {
    stopifnot(file.copy(tmp, desti))
  }
}
escriure_csv(qualitat, ruta_qualitat)
escriure_csv(categories, ruta_categories)

notes <- c(
  "# Control de qualitat - F017",
  "",
  "Font: INE - IPC provincial, indexs generals i grups ECOICOP ver.2, mitjanes anuals.",
  "Taula: 76154. Base: 2025 = 100.",
  paste0("Anys observats a l'original: ", paste(anys, collapse = ", "), "."),
  paste0("Cobertura del periode del TFM 2015-2025: ",
         if (periode_cobert) "completa." else "incompleta."),
  "",
  "## Estructura i integritat",
  "",
  paste0("- Registres analitzats: ", nrow(d), "."),
  paste0("- Provincies observades: ", length(provincies), "."),
  paste0("- Grups ECOICOP observats: ",
         length(unique(d[["Grupos ECOICOP ver.2"]])), "."),
  paste0("- Tipus de dada observats: ",
         length(unique(d[["Tipo de dato"]])), "."),
  paste0("- Codificacio emprada en la lectura: ", codificacio, "."),
  "- MD5 verificat contra el registre de procedencia.",
  "- CSV original conservat sense filtres ni modificacions.",
  "",
  "## Control de qualitat",
  "",
  paste0("- Valors numerics reconeguts: ", sum(numerics),
         "; '..': ", sum(dos_punts), "; '-': ", sum(guions),
         "; buits: ", sum(buits), "; altres: ", sum(altres), "."),
  paste0("- Claus essencials buides: ", sum(claus_buides),
         "; claus duplicades: ", sum(claus_duplicades), "."),
  paste0("- Provincia identificada: ", provincia_barcelona, "."),
  "- Serie d'interes: Indice general, Media anual i provincia de Barcelona.",
  paste0("- Serie 2015-2025: ", nrow(ipc),
         " observacions, una de numerica per any."),
  paste0("- Valor publicat de 2015: ",
         ipc$valor_original[ipc$any == 2015L], "."),
  paste0("- Valor publicat de 2025: ",
         ipc$valor_original[ipc$any == 2025L], "."),
  "",
  "## Limitacions i tasques posteriors",
  "",
  "- L'IPC es provincial, no un indicador exclusiu de la ciutat ni dels barris.",
  "- La serie esta en base 2025; no barrejar-la amb series de bases diferents.",
  "- Utilitzar l'index general anual, no els indexs de grup ni les taxes.",
  "- No es calcula cap deflactor ni s'ajusta cap preu en aquesta fase.",
  "- L'ajust dels preus nominals i la conservacio de les series nominals es tractaran a IND-01.",
  "- Les comparacions temporals s'han de fer amb una mateixa base de l'IPC.",
  "- Els valors especials, si n'hi ha, no s'interpreten automaticament com a zeros.",
  "",
  "## Fitxers de verificacio",
  "",
  paste0("- ", ruta_qualitat),
  paste0("- ", ruta_categories),
  paste0("- ", ruta_registre)
)
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nRESUM DE COMPROVACIONS F017\n")
cat("Registres analitzats:", nrow(d), "\n")
cat("Valors numerics:", sum(numerics), "\n")
cat("Claus buides / duplicades:",
    sum(claus_buides), "/", sum(claus_duplicades), "\n")
cat("IPC general de Barcelona 2015-2025: 11 observacions numeriques.\n")
cat("MD5 verificats: 1 de 1\n")
cat("Original conservat sense modificacions.\n")
cat("\nDOCUMENTACIO F017\n")
cat("Control:", ruta_qualitat, "\n")
cat("Categories:", ruta_categories, "\n")
cat("Notes:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades; revisar incidencies si n'hi ha.\n")

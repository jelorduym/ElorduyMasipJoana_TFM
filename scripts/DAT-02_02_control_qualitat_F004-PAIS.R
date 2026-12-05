# ==========================================
# DAT-02.2 - Control de qualitat de F004-PAIS
# Font: Ajuntament de Barcelona - Portal Barcelona Dades
# Període del TFM: 2015-2025
# ==========================================

# Dos ZIP originals del portal amb Metadata.txt i Taula estadistica.csv.
# Els CSV interns són Latin-1 i tenen estructures diferents: una fila de
# capçalera (país i territori), o dues (país, any i sexe).
# No s'extreuen, modifiquen ni harmonitzen els originals.

carpeta <- "dades/originals/F004-PAIS"
ruta_registre <- "metadades/registre_procedencia_F004-PAIS.csv"
noms <- c(
  "Taula estadistica - Població per país de naixement.zip",
  "Taula estadistica - Població per país de naixement i sexe.zip"
)
taules <- c("pais_naixement", "pais_naixement_sexe")
rutes <- file.path(carpeta, noms)

# 1. Verificar originals i registre de procedència
stopifnot(file.exists(ruta_registre), all(file.exists(rutes)))
registre <- read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  na.strings = character(), check.names = FALSE
)
stopifnot(
  nrow(registre) == 2L,
  identical(registre$id_font, rep("F004-PAIS", 2L)),
  identical(registre$taula, taules),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  identical(tolower(registre$md5),
            unname(as.character(tools::md5sum(rutes))))
)

# 2. Lectura dels fitxers interns sense descomprimir els ZIP
llegir_zip <- function(ruta, nom, mida) {
  stopifnot(length(mida) == 1L, !is.na(mida),
            mida > 0, mida <= .Machine$integer.max)
  con <- unz(ruta, nom, open = "rb")
  on.exit(close(con), add = TRUE)
  bytes <- readBin(con, "raw", n = as.integer(mida))
  stopifnot(length(bytes) == mida)
  txt <- iconv(rawToChar(bytes), from = "latin1", to = "UTF-8", sub = NA)
  stopifnot(length(txt) == 1L, !is.na(txt))
  strsplit(txt, "\r\n|\n|\r", perl = TRUE)[[1L]]
}

llegir_taula <- function(i) {
  llista <- utils::unzip(rutes[i], list = TRUE)
  interns <- c("Metadata.txt", "Taula estadistica.csv")
  stopifnot(nrow(llista) == 2L, setequal(llista$Name, interns),
            all(llista$Length > 0))

  linies <- llegir_zip(rutes[i], "Taula estadistica.csv",
                       llista$Length[match("Taula estadistica.csv", llista$Name)])
  n_cap <- if (i == 1L) 1L else 2L
  cap <- strsplit(linies[1L], ";", fixed = TRUE)[[1L]]
  stopifnot(length(linies) > n_cap, length(cap) >= 3L)
  if (i == 1L) {
    stopifnot(identical(cap[1:2], c("Territori", "País de naixement")))
    anys_txt <- cap[-c(1L, 2L)]
    n_cols <- 2L + length(anys_txt)
  } else {
    stopifnot(identical(cap[1L], "País de naixement"))
    anys_txt <- cap[-1L]
    sexes <- strsplit(linies[2L], ";", fixed = TRUE)[[1L]]
    stopifnot(
      length(sexes) == 1L + 2L * length(anys_txt),
      identical(sexes[-1L], rep(c("Dona", "Home"), length(anys_txt)))
    )
    n_cols <- 1L + 2L * length(anys_txt)
  }
  stopifnot(all(grepl("^01 Gen\\. [0-9]{4}$", anys_txt)))
  anys <- as.integer(sub("^01 Gen\\. ", "", anys_txt))
  stopifnot(
    identical(anys, seq.int(min(anys), max(anys))),
    all(2015:2025 %in% anys)
  )

  dades_txt <- linies[-seq_len(n_cap)]
  # Verificar l'amplada real, també si hi ha camps finals buits.
  n_separadors <- nchar(gsub("[^;]", "", dades_txt))
  stopifnot(all(n_separadors == n_cols - 1L))
  con <- textConnection(dades_txt)
  dades <- tryCatch(
    read.table(
      con, sep = ";", header = FALSE,
      col.names = paste0("V", seq_len(n_cols)),
      colClasses = "character", na.strings = character(),
      check.names = FALSE, quote = "\"", comment.char = "",
      fill = TRUE, blank.lines.skip = FALSE
    ),
    finally = close(con)
  )
  stopifnot(nrow(dades) == length(dades_txt), ncol(dades) == n_cols)
  list(dades = dades, anys = anys)
}

territorial <- llegir_taula(1L)
sexe <- llegir_taula(2L)

# 3. Identificadors, cobertura territorial i categories observades
territoris <- trimws(territorial$dades$V1)
pais_territorial <- trimws(territorial$dades$V2)
pais_sexe <- trimws(sexe$dades$V1)

buit <- function(x) is.na(x) | !nzchar(trimws(x))
claus_buides <- c(
  sum(buit(territoris) | buit(pais_territorial)),
  sum(buit(pais_sexe))
)
claus_duplicades <- c(
  sum(duplicated(data.frame(territori = territoris,
                            pais = pais_territorial))),
  sum(duplicated(pais_sexe))
)

anys_territorial <- territorial$anys
anys_sexe <- sexe$anys
anys_observats <- sort(unique(c(anys_territorial, anys_sexe)))
anys_tfm <- 2015:2025
territoris_observats <- sort(unique(territoris))
paisos_territorial <- sort(unique(pais_territorial))
paisos_sexe <- sort(unique(pais_sexe))

# Les etiquetes inclouen, si escau, "No consta"; no totes són països.
stopifnot(
  !anyNA(c(anys_territorial, anys_sexe)),
  length(territoris_observats) > 0L,
  "Barcelona" %in% territoris_observats
)

# 4. Control dels valors sense atribuir significat a '..' ni '-'
classificar <- function(x) {
  val <- trimws(as.vector(x))
  val[is.na(val)] <- ""
  numeric <- grepl("^[0-9]+$", val)
  dos_punts <- val == ".."
  guio <- val == "-"
  buits <- val == ""
  altres <- !(numeric | dos_punts | guio | buits)
  c(
    valors_numerics = sum(numeric),
    valors_dos_punts = sum(dos_punts),
    valors_guio = sum(guio),
    valors_buits = sum(buits),
    altres_no_numerics = sum(altres),
    zeros_explicits = sum(val == "0")
  )
}

resum_any <- function(i) {
  d <- if (i == 1L) territorial$dades else sexe$dades
  anys <- if (i == 1L) anys_territorial else anys_sexe
  mat <- if (i == 1L) {
    as.matrix(d[, -(1:2), drop = FALSE])
  } else {
    as.matrix(d[, -1L, drop = FALSE])
  }
  n_territoris <- if (i == 1L) length(territoris_observats) else 1L
  n_paisos <- if (i == 1L) length(paisos_territorial) else length(paisos_sexe)

  do.call(rbind, lapply(seq_along(anys), function(j) {
    cols <- if (i == 1L) j else (2L * j - 1L):(2L * j)
    valors <- mat[, cols, drop = FALSE]
    recomptes <- classificar(valors)
    stopifnot(sum(recomptes[1:5]) == length(valors))
    data.frame(
      taula = taules[i], any = anys[j],
      registres_csv = nrow(d),
      territoris_observats = n_territoris,
      categories_pais = n_paisos,
      sexes_observats = if (i == 1L) 0L else 2L,
      cel_les_valor = length(valors),
      valors_numerics = unname(recomptes["valors_numerics"]),
      valors_dos_punts = unname(recomptes["valors_dos_punts"]),
      valors_guio = unname(recomptes["valors_guio"]),
      valors_buits = unname(recomptes["valors_buits"]),
      altres_no_numerics = unname(recomptes["altres_no_numerics"]),
      zeros_explicits = unname(recomptes["zeros_explicits"]),
      claus_buides = claus_buides[i],
      claus_duplicades = claus_duplicades[i],
      stringsAsFactors = FALSE
    )
  }))
}

qualitat <- rbind(resum_any(1L), resum_any(2L))
rownames(qualitat) <- NULL
stopifnot(
  all(qualitat$cel_les_valor == rowSums(qualitat[c(
    "valors_numerics", "valors_dos_punts", "valors_guio",
    "valors_buits", "altres_no_numerics"
  )])),
  all(anys_tfm %in% anys_territorial),
  all(anys_tfm %in% anys_sexe)
)

# 5. Disponibilitat per territori i categories, sense transformar dades
mat_territorial <- as.matrix(territorial$dades[, -(1:2), drop = FALSE])
cols_tfm <- which(anys_territorial %in% anys_tfm)

disponibilitat <- do.call(rbind, lapply(territoris_observats, function(t) {
  idx <- which(territoris == t)
  x <- mat_territorial[idx, cols_tfm, drop = FALSE]
  cts <- classificar(x)
  data.frame(
    territori = t,
    categories_pais = length(unique(pais_territorial[idx])),
    anys_tfm = length(cols_tfm),
    cel_les_valor = length(x),
    valors_numerics = unname(cts["valors_numerics"]),
    valors_dos_punts = unname(cts["valors_dos_punts"]),
    valors_guio = unname(cts["valors_guio"]),
    valors_buits = unname(cts["valors_buits"]),
    altres_no_numerics = unname(cts["altres_no_numerics"]),
    stringsAsFactors = FALSE
  )
}))
rownames(disponibilitat) <- NULL

paisos <- sort(unique(c(paisos_territorial, paisos_sexe)))
categories <- data.frame(
  categoria_pais = paisos,
  a_taula_territorial = paisos %in% paisos_territorial,
  a_taula_sexe = paisos %in% paisos_sexe,
  territoris_on_apareix = vapply(paisos, function(p) {
    length(unique(territoris[pais_territorial == p]))
  }, integer(1)),
  stringsAsFactors = FALSE
)

# 6. Documentar sense reescriure resultats ja verificats
escriure_csv <- function(dades, ruta) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  write.csv(dades, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta)) {
    stopifnot(identical(
      readLines(ruta, encoding = "UTF-8", warn = FALSE),
      readLines(tmp, encoding = "UTF-8", warn = FALSE)
    ))
  } else {
    stopifnot(file.copy(tmp, ruta))
  }
}

escriure_notes <- function(linies, ruta) {
  if (file.exists(ruta)) {
    stopifnot(identical(
      readLines(ruta, encoding = "UTF-8", warn = FALSE), linies
    ))
  } else {
    con <- file(ruta, open = "wb")
    tryCatch(writeLines(enc2utf8(linies), con, useBytes = TRUE),
             finally = close(con))
  }
}

notes <- c(
  "# Control de qualitat - F004-PAIS",
  "",
  "Font: Ajuntament de Barcelona, Portal Barcelona Dades (D3).",
  "Originals: dos ZIP exportats manualment; URL directa dels ZIP no verificada.",
  paste0("Identificadors de les taules: ", paste(registre$id_portal, collapse = "; "), "."),
  paste0("Cobertura observada: ", min(anys_observats), "-", max(anys_observats),
         "; el període 2015-2025 està disponible a totes dues taules."),
  "",
  "## Estructura i territori",
  "",
  paste0("- Població per país de naixement: ", nrow(territorial$dades),
         " registres, ", length(territoris_observats),
         " territoris (Barcelona i districtes), ", length(paisos_territorial),
         " etiquetes de país; una columna per any."),
  paste0("- Població per país de naixement i sexe: ", nrow(sexe$dades),
         " registres de Barcelona, ", length(paisos_sexe),
         " etiquetes de país, dues columnes per any (Dona i Home)."),
  paste0("- Categories comunes a totes dues taules: ",
         length(intersect(paisos_territorial, paisos_sexe)), "."),
  "- Els territoris i les categories són etiquetes del portal, no codis harmonitzats.",
  "- Les categories poden incloure 'No consta'; no són necessàriament països individuals.",
  "",
  "## Qualitat i limitacions",
  "",
  paste0("- Claus buides: ", paste(claus_buides, collapse = " / "),
         " (territorial / sexe)."),
  paste0("- Claus duplicades: ", paste(claus_duplicades, collapse = " / "),
         " (territorial / sexe)."),
  paste0("- Total de cel·les numèriques: ", sum(qualitat$valors_numerics),
         "; '..': ", sum(qualitat$valors_dos_punts),
         "; '-': ", sum(qualitat$valors_guio),
         "; buides: ", sum(qualitat$valors_buits),
         "; altres no numèriques: ", sum(qualitat$altres_no_numerics), "."),
  "- El significat de '..' i '-' no està verificat; no s'interpreten com a zero ni s'imputen.",
  "- Els recomptes per territori no són necessàriament comparables, perquè la disponibilitat de categories varia.",
  "- La taula per sexe només ofereix informació de ciutat; no s'atribueix als districtes o barris.",
  "- No es fan comparacions de totals entre taules, ni amb F004, F004-ALT o F004-INE.",
  "- No s'ha verificat la comparabilitat temporal dels països ni l'estabilitat de les categories.",
  "",
  "## Traçabilitat",
  "",
  "- Els dos ZIP originals (incloent Metadata.txt) s'han preservat sense extracció ni modificacions.",
  "- Els dos MD5 s'han contrastat amb el registre de procedència.",
  "- Control anual: metadades/control_qualitat_F004-PAIS.csv.",
  "- Disponibilitat territorial del període 2015-2025: metadades/disponibilitat_territorial_F004-PAIS.csv.",
  "- Categories: metadades/categories_F004-PAIS.csv.",
  "- Procedència: metadades/registre_procedencia_F004-PAIS.csv."
)

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F004-PAIS.csv"
ruta_disp <- "metadades/disponibilitat_territorial_F004-PAIS.csv"
ruta_cats <- "metadades/categories_F004-PAIS.csv"
ruta_notes <- "metadades/notes_qualitat_F004-PAIS.md"
escriure_csv(qualitat, ruta_qualitat)
escriure_csv(disponibilitat, ruta_disp)
escriure_csv(categories, ruta_cats)
escriure_notes(notes, ruta_notes)

# 7. Resum de l'execució
cat("\nDAT-02.2 - CONTROL DE QUALITAT F004-PAIS\n")
print(qualitat[qualitat$any %in% anys_tfm,
               c("taula", "any", "registres_csv", "territoris_observats",
                 "categories_pais", "sexes_observats", "cel_les_valor",
                 "valors_numerics", "valors_dos_punts", "valors_guio",
                 "valors_buits", "altres_no_numerics")], row.names = FALSE)
cat("\nCOBERTURA I CLAUS\n")
cat("Anys observats per taula:", paste0(taules, " [",
                                        c(paste(range(anys_territorial), collapse = "-"),
                                          paste(range(anys_sexe), collapse = "-")), "]", collapse = "; "), "\n")
cat("Període 2015-2025 cobert a totes dues: TRUE\n")
cat("Territoris:", paste(territoris_observats, collapse = "; "), "\n")
cat("Categories comuns de país:", length(intersect(paisos_territorial, paisos_sexe)), "\n")
cat("Claus buides (territorial / sexe):", paste(claus_buides, collapse = " / "), "\n")
cat("Claus duplicades (territorial / sexe):", paste(claus_duplicades, collapse = " / "), "\n")
cat("MD5 verificats: 2 de 2\n")
cat("Originals conservats sense extracció ni modificacions.\n")
cat("\nDOCUMENTACIÓ F004-PAIS\n")
cat("Control:", ruta_qualitat, "\n")
cat("Disponibilitat territorial:", ruta_disp, "\n")
cat("Categories:", ruta_cats, "\n")
cat("Notes:", ruta_notes, "\n")
cat("Registre de procedència modificat: NO\n")
cat("Validació i documentació completades; revisar incidències si n'hi ha.\n")

# ==========================================
# DAT-02.2 - Control de qualitat de F014
# Font: Portal Barcelona Dades - Habitatges d'ús turístic
# Període del TFM: 2015-2025 (segons cobertura de cada sèrie)
# ==========================================

# 1. Verificar originals i registre de procedència
carpeta <- "dades/originals/F014"
ruta_registre <- "metadades/registre_procedencia_F014.csv"
stopifnot(dir.exists("scripts"), dir.exists(carpeta),
          file.exists(ruta_registre))

registre <- utils::read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  check.names = FALSE, stringsAsFactors = FALSE
)
series <- c("HUT", "Places_HUT", "Allotjaments_categoria")
camps <- c("id_font", "serie", "fitxer", "ruta_local", "md5",
           "md5_csv", "md5_metadades")
stopifnot(all(camps %in% names(registre)),
          nrow(registre) == 3L, !anyDuplicated(registre$serie),
          setequal(registre$serie, series),
          all(registre$id_font == "F014"))
registre <- registre[match(series, registre$serie), , drop = FALSE]
rownames(registre) <- NULL

# 2. Llegir els CSV sense modificar els ZIP i verificar els MD5
llegir_original <- function(i) {
  ruta <- registre$ruta_local[i]
  stopifnot(file.exists(ruta),
            identical(registre$fitxer[i], basename(ruta)),
            identical(registre$md5[i],
                      unname(as.character(tools::md5sum(ruta)))))

  tmp <- tempfile(pattern = "F014_qualitat_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  membres <- c("Metadata.txt", "Taula estadistica.csv")
  idx <- utils::unzip(ruta, list = TRUE)$Name
  stopifnot(length(idx) == 2L, setequal(idx, membres))
  utils::unzip(ruta, files = membres, exdir = tmp)
  rutes <- file.path(tmp, membres)
  md5 <- unname(as.character(tools::md5sum(rutes)))
  stopifnot(identical(md5[1L], registre$md5_metadades[i]),
            identical(md5[2L], registre$md5_csv[i]))

  utils::read.table(
    rutes[2L], header = TRUE, sep = ";", dec = ",", quote = "",
    comment.char = "", fill = FALSE, check.names = FALSE,
    colClasses = "character", stringsAsFactors = FALSE,
    fileEncoding = "CP1252"
  )
}
taules <- setNames(lapply(seq_len(nrow(registre)), llegir_original), series)

# 3. Estructura, claus i cobertura territorial
anys_esperats <- list(
  HUT = 2014:2025,
  Places_HUT = 2017:2025,
  Allotjaments_categoria = 2017:2025
)
districtes <- c(
  "Ciutat Vella", "Eixample", "Sants-Montjuïc", "Les Corts",
  "Sarrià-Sant Gervasi", "Gràcia", "Horta-Guinardó", "Nou Barris",
  "Sant Andreu (Districte)", "Sant Martí"
)

for (serie in series) {
  dades <- taules[[serie]]
  claus <- if (serie == "Allotjaments_categoria") {
    c("Territori", "Categoria allotjament")
  } else "Territori"
  columnes <- c(claus, paste0("31 Des. ", anys_esperats[[serie]]))
  territoris <- unique(dades$Territori)
  files_esperades <- if (serie == "Allotjaments_categoria") 407L else 76L
  stopifnot(
    identical(names(dades), columnes),
    nrow(dades) == files_esperades,
    !anyNA(dades[claus]),
    all(vapply(dades[claus], function(x) all(nzchar(trimws(x))), logical(1))),
    !anyDuplicated(dades[claus]),
    length(territoris) == 76L,
    "Barcelona" %in% territoris,
    all(districtes %in% territoris),
    length(setdiff(territoris, c("Barcelona", districtes))) == 65L
  )
}
stopifnot(
  length(unique(taules$Allotjaments_categoria$`Categoria allotjament`)) == 17L,
  all(vapply(taules, function(d) {
    setequal(unique(d$Territori), unique(taules$HUT$Territori))
  }, logical(1)))
)

# 4. Valors per any, sèrie i àmbit territorial
control_qualitat <- do.call(rbind, lapply(series, function(serie) {
  dades <- taules[[serie]]
  ambit <- ifelse(dades$Territori == "Barcelona", "ciutat",
                  ifelse(dades$Territori %in% districtes, "districte", "barri"))
  do.call(rbind, lapply(anys_esperats[[serie]], function(any) {
    columna <- paste0("31 Des. ", any)
    do.call(rbind, lapply(c("ciutat", "districte", "barri"), function(a) {
      x <- trimws(as.character(dades[[columna]][ambit == a]))
      buit <- is.na(x) | x == ""
      numeric <- !buit & grepl("^[0-9]+$", x)
      guio <- !buit & x == "-"
      altre <- !(numeric | guio | buit)
      x_num <- as.numeric(x[numeric])
      data.frame(
        id_font = "F014", serie = serie, any = any, ambit = a,
        territoris = length(unique(dades$Territori[ambit == a])),
        registres = length(x), numerics = sum(numeric), guions = sum(guio),
        buits = sum(buit), altres = sum(altre), zeros = sum(x_num == 0),
        negatius = sum(x_num < 0), stringsAsFactors = FALSE
      )
    }))
  }))
}))
rownames(control_qualitat) <- NULL

stopifnot(
  nrow(control_qualitat) == 90L,
  all(control_qualitat$numerics + control_qualitat$guions +
        control_qualitat$buits + control_qualitat$altres ==
        control_qualitat$registres),
  all(control_qualitat$buits == 0L),
  all(control_qualitat$altres == 0L),
  all(control_qualitat$negatius == 0L)
)

# 5. Resum de disponibilitat per sèrie i àmbit
claus_disponibilitat <- unique(control_qualitat[, c("serie", "ambit")])
disponibilitat <- do.call(rbind, lapply(seq_len(nrow(claus_disponibilitat)),
                                        function(i) {
                                          grup <- claus_disponibilitat[i, ]
                                          d <- control_qualitat[
                                            control_qualitat$serie == grup$serie &
                                              control_qualitat$ambit == grup$ambit, , drop = FALSE
                                          ]
                                          data.frame(
                                            serie = grup$serie, ambit = grup$ambit,
                                            anys = nrow(d), territoris = unique(d$territoris)[1L],
                                            registres = sum(d$registres), numerics = sum(d$numerics),
                                            guions = sum(d$guions), buits = sum(d$buits),
                                            altres = sum(d$altres), stringsAsFactors = FALSE
                                          )
                                        }))
rownames(disponibilitat) <- NULL
stopifnot(nrow(disponibilitat) == 9L)

# 6. Notes: limitacions observades, sense interpretacions no verificades
notes <- c(
  "# F014 - Notes del control de qualitat (DAT-02.2)", "",
  "## Procedència i estructura",
  "- Font: Ajuntament de Barcelona, Portal Barcelona Dades.",
  "- Tres ZIP originals: HUT, places en HUT i establiments per categoria.",
  "- Cada ZIP inclou `Metadata.txt` i `Taula estadistica.csv`.",
  "- CSV: separador `;`, codificació Windows-1252; unitat `Nombre`.",
  "- MD5 contrastats amb el registre: 3 ZIP i 6 fitxers interns.",
  "- Els originals es conserven sense modificacions.", "",
  "## Cobertura",
  "- HUT: 2014-2025; per al TFM, 2015-2025.",
  "- Places en HUT i establiments per categoria: 2017-2025.",
  "- Referència temporal: 31 de desembre de cada any.",
  "- Cada sèrie conté 76 territoris: Barcelona, 10 districtes i 65 barris.",
  "- No apareixen els 73 barris a l'exportació; els CSV no aporten codis territorials.",
  "- La tercera taula conté 407 files i 17 categories d'allotjament.", "",
  "## Disponibilitat i limitacions",
  paste0("- Total de guions a les tres sèries: ", sum(control_qualitat$guions), "."),
  "- El símbol `-` es manté diferenciat: no s'interpreta automàticament com a zero.",
  "- Places en HUT: els 65 barris presenten `-` el 2017, 2018 i 2019.",
  "- A la taula per categoria canvia marcadament la disponibilitat el 2023; no s'infereix un canvi real en l'activitat turística.",
  "- Cal verificar en una fase posterior la interpretació dels guions, els 8 barris absents i la comparabilitat temporal.",
  "- Cal revisar posteriorment la coherència dels totals entre ciutat, districtes i barris.",
  "- No s'han comparat ni harmonitzat les tres sèries en aquesta fase.", "",
  "## Fitxers de seguiment",
  "- `metadades/control_qualitat_F014.csv`: 90 files (sèrie-any-àmbit).",
  "- `metadades/disponibilitat_categories_F014.csv`: 9 files (sèrie-àmbit).",
  "- `metadades/registre_procedencia_F014.csv`: registre anterior al control, no modificat."
)

# 7. Documentar sense sobreescriure fitxers diferents
escriu_si_coincideix <- function(ruta, escriu) {
  temporal <- tempfile(pattern = "F014_doc_", tmpdir = dirname(ruta))
  on.exit(unlink(temporal), add = TRUE)
  escriu(temporal)
  if (file.exists(ruta)) {
    if (!identical(unname(tools::md5sum(ruta)),
                   unname(tools::md5sum(temporal)))) {
      stop("F014: fitxer de documentació existent diferent: ", ruta)
    }
  } else if (!file.copy(temporal, ruta, overwrite = FALSE)) {
    stop("F014: no s'ha pogut crear el fitxer: ", ruta)
  }
}

ruta_control <- "metadades/control_qualitat_F014.csv"
ruta_disponibilitat <- "metadades/disponibilitat_categories_F014.csv"
ruta_notes <- "metadades/notes_qualitat_F014.md"

escriu_si_coincideix(ruta_control, function(ruta) {
  utils::write.csv(control_qualitat, ruta, row.names = FALSE,
                   fileEncoding = "UTF-8")
})
escriu_si_coincideix(ruta_disponibilitat, function(ruta) {
  utils::write.csv(disponibilitat, ruta, row.names = FALSE,
                   fileEncoding = "UTF-8")
})
escriu_si_coincideix(ruta_notes, function(ruta) {
  writeLines(enc2utf8(notes), ruta, useBytes = TRUE)
})

# 8. Resum
cat("\nDAT-02.2 - CONTROL DE QUALITAT F014\n")
print(aggregate(cbind(registres, numerics, guions, buits, altres) ~ serie,
                data = control_qualitat, FUN = sum), row.names = FALSE)
cat("Files de control:", nrow(control_qualitat), "\n")
cat("Files de disponibilitat:", nrow(disponibilitat), "\n")
cat("Registre de procedència modificat: NO\n")
cat("Notes metodològiques:", ruta_notes, "\n")
cat("Validació i documentació completades correctament.\n")

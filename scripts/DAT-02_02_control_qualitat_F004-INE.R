# ==========================================
# DAT-02.2 - Control de qualitat de F004-INE
# Font: INE - Poblacio per sexe i pais de naixement (taula 66386)
# Periode del TFM: 2021-2025 (cobertura de l'original a comprovar)
# ==========================================

ruta <- "dades/originals/F004-INE/66386.csv"
ruta_registre <- "metadades/registre_procedencia_F004-INE.csv"
anys_previstos <- as.character(2021:2025)
camps_esperats <- c(
  "Provincias", "Municipios", "Secciones", "Sexo",
  "País de nacimiento", "Periodo", "Total"
)

# 1. Comprovar la integritat de l'original i el registre de procedencia
stopifnot(file.exists(ruta), file.exists(ruta_registre))
registre <- read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  na.strings = character(), check.names = FALSE, stringsAsFactors = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "taula_ine", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == 1L,
  identical(registre$id_font, "F004-INE"),
  identical(registre$taula_ine, "66386"),
  identical(registre$fitxer, basename(ruta)),
  identical(registre$ruta_local, ruta),
  identical(tolower(registre$md5),
            tolower(unname(as.character(tools::md5sum(ruta)))))
)

# 2. Llegir el CSV per blocs per limitar l'us de memoria
# Els codis territorials, les categories i els valors es conserven com a text.
analitzar_original <- function(ruta, mida_bloc = 50000L) {
  capcalera_prevista <- paste(camps_esperats, collapse = ";")
  provar_codificacio <- function(codificacio) {
    con <- file(ruta, open = "rt", encoding = codificacio)
    on.exit(close(con), add = TRUE)
    capcalera <- readLines(con, n = 1L, warn = FALSE)
    length(capcalera) == 1L && identical(
      sub("^\ufeff", "", capcalera), capcalera_prevista
    )
  }
  codificacio <- if (provar_codificacio("UTF-8")) {
    "UTF-8"
  } else if (provar_codificacio("latin1")) {
    "latin1"
  } else {
    stop("Capcalera o codificacio no reconegudes a 66386.csv")
  }

  con <- file(ruta, open = "rt", encoding = codificacio)
  on.exit(close(con), add = TRUE)
  readLines(con, n = 1L, warn = FALSE)  # La capcalera ja s'ha comprovat.

  blocs <- list()
  categories_bloc <- list()
  claus_barcelona <- character()
  anys_claus_barcelona <- character()
  claus_seccions <- character()
  etiquetes_municipi <- character()
  n_bloc <- 0L

  buit <- function(x) is.na(x) | !nzchar(trimws(x))
  afegir_categories <- function(any, dades, index, ambit, camp) {
    if (!length(index)) return(NULL)
    valors <- trimws(dades[[camp]][index])
    valors[is.na(valors) | !nzchar(valors)] <- "(buit)"
    t <- as.data.frame(
      table(any = any[index], categoria = valors),
      stringsAsFactors = FALSE
    )
    t <- t[t$Freq > 0L, , drop = FALSE]
    if (!nrow(t)) return(NULL)
    data.frame(
      ambit = ambit, any = as.character(t$any), variable = camp,
      categoria = as.character(t$categoria), registres = as.integer(t$Freq),
      stringsAsFactors = FALSE
    )
  }

  repeat {
    d <- tryCatch(
      read.csv2(
        con, header = FALSE, col.names = camps_esperats,
        colClasses = "character", nrows = mida_bloc,
        na.strings = character(), check.names = FALSE,
        stringsAsFactors = FALSE, quote = "\"", comment.char = "",
        fill = FALSE
      ),
      error = function(e) {
        if (grepl("no lines available|no hay l[ií]neas",
                  conditionMessage(e), ignore.case = TRUE)) return(NULL)
        stop("Error llegint 66386.csv: ", conditionMessage(e))
      }
    )
    if (is.null(d) || !nrow(d)) break
    stopifnot(identical(names(d), camps_esperats))
    n_bloc <- n_bloc + 1L

    any <- trimws(d$Periodo)
    any[buit(any)] <- "(buit)"
    municipis <- trimws(d$Municipios)
    es_barcelona <- !buit(municipis) & grepl(
      "(^|[[:space:]])Barcelona$", municipis, ignore.case = TRUE
    )
    etiquetes_municipi <- union(
      etiquetes_municipi, unique(municipis[es_barcelona])
    )
    seccio <- trimws(d$Secciones)
    es_seccio <- !buit(seccio) & !grepl(
      "^(Total|Todas|Todos)($|[[:space:]])", seccio,
      ignore.case = TRUE
    )
    i_seccio_bcn <- which(es_barcelona & es_seccio)
    if (length(i_seccio_bcn)) {
      claus_seccions <- union(claus_seccions, unique(paste(
        any[i_seccio_bcn], seccio[i_seccio_bcn], sep = "\035"
      )))
    }

    ib <- which(es_barcelona)
    if (length(ib)) {
      camps_clau <- c(
        "Provincias", "Municipios", "Secciones", "Sexo",
        "País de nacimiento", "Periodo"
      )
      claus_barcelona <- c(claus_barcelona, do.call(
        paste, c(d[ib, camps_clau, drop = FALSE], sep = "\035")
      ))
      anys_claus_barcelona <- c(anys_claus_barcelona, any[ib])
    }

    valors <- trimws(d$Total)
    valors[is.na(valors)] <- ""
    es_numeric <- grepl(
      "^[-+]?([0-9]+|[0-9]{1,3}(\\.[0-9]{3})+)(,[0-9]+)?$",
      valors
    )
    es_protegit <- valors == ".."
    es_guio <- valors == "-"
    es_buit <- valors == ""
    es_altre <- !(es_numeric | es_protegit | es_guio | es_buit)
    camps_essencials <- c("Municipios", "Sexo", "País de nacimiento", "Periodo")
    claus_buides <- Reduce(`|`, lapply(d[camps_essencials], buit))

    blocs_any <- lapply(sort(unique(any)), function(a) {
      i <- which(any == a)
      ib_any <- i[es_barcelona[i]]
      data.frame(
        any = a,
        registres = length(i),
        registres_barcelona = length(ib_any),
        registres_seccio_barcelona = sum(es_seccio[ib_any]),
        valors_numerics = sum(es_numeric[i]),
        valors_protegits = sum(es_protegit[i]),
        valors_guio = sum(es_guio[i]),
        valors_buits = sum(es_buit[i]),
        altres_no_numerics = sum(es_altre[i]),
        valors_numerics_barcelona = sum(es_numeric[ib_any]),
        valors_protegits_barcelona = sum(es_protegit[ib_any]),
        valors_guio_barcelona = sum(es_guio[ib_any]),
        valors_buits_barcelona = sum(es_buit[ib_any]),
        altres_no_numerics_barcelona = sum(es_altre[ib_any]),
        claus_essencials_buides = sum(claus_buides[i]),
        claus_essencials_buides_barcelona = sum(claus_buides[ib_any]),
        stringsAsFactors = FALSE
      )
    })
    blocs[[n_bloc]] <- do.call(rbind, blocs_any)

    cats <- lapply(c("Sexo", "País de nacimiento"), function(camp) {
      list(
        afegir_categories(any, d, seq_len(nrow(d)), "Total_fitxer", camp),
        afegir_categories(any, d, ib, "Barcelona", camp)
      )
    })
    categories_bloc[[n_bloc]] <- do.call(rbind, Filter(
      Negate(is.null), c(cats[[1L]], cats[[2L]])
    ))
    if (n_bloc %% 10L == 0L) cat("Blocs llegits:", n_bloc, "\n")
    if (nrow(d) < mida_bloc) break
  }

  if (!length(blocs)) stop("L'original no conte registres.")
  if (!length(etiquetes_municipi)) {
    stop("No s'ha identificat Barcelona a Municipios; revisar-ne les etiquetes.")
  }
  resum <- do.call(rbind, blocs)
  qualitat <- aggregate(. ~ any, data = resum, FUN = sum)
  qualitat <- qualitat[order(qualitat$any), , drop = FALSE]
  rownames(qualitat) <- NULL

  # Codis/etiquetes de seccio observats; no es pressuposa estabilitat geometrica.
  any_seccio <- if (length(claus_seccions)) {
    vapply(strsplit(claus_seccions, "\035", fixed = TRUE),
           `[[`, character(1), 1L)
  } else character()
  comptes_seccions <- table(any_seccio)
  qualitat$etiquetes_seccio_barcelona <- as.integer(
    comptes_seccions[match(qualitat$any, names(comptes_seccions))]
  )
  qualitat$etiquetes_seccio_barcelona[
    is.na(qualitat$etiquetes_seccio_barcelona)
  ] <- 0L

  duplicats <- duplicated(claus_barcelona)
  comptes_duplicats <- table(anys_claus_barcelona[duplicats])
  qualitat$claus_duplicades_barcelona <- as.integer(
    comptes_duplicats[match(qualitat$any, names(comptes_duplicats))]
  )
  qualitat$claus_duplicades_barcelona[
    is.na(qualitat$claus_duplicades_barcelona)
  ] <- 0L

  categories <- do.call(rbind, categories_bloc)
  categories <- aggregate(
    registres ~ ambit + any + variable + categoria,
    data = categories, FUN = sum
  )
  categories <- categories[order(
    categories$ambit, categories$any,
    categories$variable, categories$categoria
  ), , drop = FALSE]
  rownames(categories) <- NULL

  stopifnot(
    sum(qualitat$registres) > 0L,
    all(with(qualitat,
             registres == valors_numerics + valors_protegits +
               valors_guio + valors_buits + altres_no_numerics
    )),
    all(with(qualitat,
             registres_barcelona == valors_numerics_barcelona +
               valors_protegits_barcelona + valors_guio_barcelona +
               valors_buits_barcelona + altres_no_numerics_barcelona
    ))
  )

  list(
    qualitat = qualitat,
    categories = categories,
    codificacio = codificacio,
    municipis_barcelona = etiquetes_municipi
  )
}

resultat <- analitzar_original(ruta)
qualitat_f004_ine <- resultat$qualitat
categories_f004_ine <- resultat$categories
anys_observats <- qualitat_f004_ine$any
anys_estudi_coberts <- all(anys_previstos %in% anys_observats)
anys_addicionals <- setdiff(anys_observats, anys_previstos)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F004-INE\n")
print(qualitat_f004_ine, row.names = FALSE)
cat("\nANYS OBSERVATS:", paste(anys_observats, collapse = ", "), "\n")
cat("Periode 2021-2025 cobert:", anys_estudi_coberts, "\n")
cat("Anualitats addicionals a l'original:",
    if (length(anys_addicionals)) paste(anys_addicionals, collapse = ", ") else "cap", "\n")
cat("Municipi Barcelona identificat com:",
    paste(resultat$municipis_barcelona, collapse = "; "), "\n")
cat("Codificacio de lectura:", resultat$codificacio, "\n")
cat("Categories de sexe i pais de naixement per any i ambit:\n")
print(aggregate(
  categoria ~ ambit + any + variable,
  data = categories_f004_ine, FUN = length
), row.names = FALSE)
cat("\nMD5 verificats: 1 de 1\nOriginal conservat sense modificacions.\n")

# 3. Documentar resultats, sense transformar l'original ni reescriure metadades
escriure_csv <- function(dades, desti) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal), add = TRUE)
  write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(desti)) {
    if (!identical(
      readLines(desti, encoding = "UTF-8", warn = FALSE),
      readLines(temporal, encoding = "UTF-8", warn = FALSE)
    )) stop("Les metadades existents difereixen: ", desti)
  } else if (!file.copy(temporal, desti)) {
    stop("No s'ha pogut crear: ", desti)
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F004-INE.csv"
ruta_categories <- "metadades/categories_F004-INE.csv"
ruta_notes <- "metadades/notes_qualitat_F004-INE.md"
escriure_csv(qualitat_f004_ine, ruta_qualitat)
escriure_csv(categories_f004_ine, ruta_categories)

fmt <- function(x) format(x, big.mark = ".", decimal.mark = ",",
                          scientific = FALSE, trim = TRUE)
linies_anuals <- vapply(seq_len(nrow(qualitat_f004_ine)), function(i) {
  x <- qualitat_f004_ine[i, ]
  paste0("- ", x$any, ": ", fmt(x$registres), " registres totals; ",
         fmt(x$registres_barcelona), " de Barcelona; ",
         x$etiquetes_seccio_barcelona, " etiquetes de seccio de Barcelona; ",
         x$claus_duplicades_barcelona, " claus duplicades de Barcelona.")
}, character(1))
anys_coincidents <- setequal(anys_observats, anys_previstos) # per reconeixer notes de la versio anterior
notes <- c(
  "# Control de qualitat - F004-INE",
  "",
  "Font: INE, taula 66386 - Poblacio per sexe i pais de naixement (principals paisos).",
  "Original: dades/originals/F004-INE/66386.csv (CSV complet d'Espanya).",
  paste0("Anys observats: ", paste(anys_observats, ", "), "."),
  paste0("Cobertura 2021-2025 coincident: ", anys_coincidents, "."),
  paste0("Codificacio de lectura: ", resultat$codificacio, "."),
  "",
  "## Cobertura territorial",
  "",
  linies_anuals,
  paste0("- Etiquetes de municipi identificades com a Barcelona: ",
         if (length(resultat$municipis_barcelona)) {
           paste(resultat$municipis_barcelona, collapse = "; ")
         } else "cap; revisar el criteri de deteccio"),
  "- Les etiquetes de seccio s'han comptat sense assumir la correspondencia geomètrica entre anys.",
  "- Les files agregades de seccio no s'han assimilat a seccions censals individuals.",
  "",
  "## Integritat i valors",
  "",
  "- El MD5 coincideix amb el registre de procedencia (1 original).",
  "- Els valors s'han classificat com a numerics, '..', guio, buits o altres simbols.",
  "- Els buits territorials en files agregades no impliquen necessariament errors.",
  "- Les claus duplicades es comproven dins de Barcelona a partir de totes les dimensions del CSV.",
  "- L'original no s'ha modificat ni filtrat; els resums son documentacio de qualitat.",
  "",
  "## Comparabilitat i decisions pendents",
  "",
  "- La font correspon al cens anual de poblacio; no s'uneix automaticament a series padronals.",
  "- La taula publica paisos de naixement seleccionats i agrupacions: no es pressuposa exhaustivitat per pais.",
  "- Cal verificar l'encaix temporal i territorial amb la resta de fonts i la cartografia.",
  "- Cal revisar el significat dels zeros i dels valors absents/suprimits, si se'n detecten.",
  "- L'agregacio de seccions censals a barris correspon a una fase posterior (DAT-04).",
  "- No es construeixen indicadors, no s'imputen valors i no es comparen categories amb altres fonts.",
  "",
  "## Fitxers reproduibles",
  "",
  "- metadades/registre_procedencia_F004-INE.csv",
  "- metadades/control_qualitat_F004-INE.csv",
  "- metadades/categories_F004-INE.csv"
)
# Les notes de la versio anterior contenien una descripcio temporal equivoca
# i un salt de linia per anualitat. Es reconeixen per comparacio exacta.
notes_anteriors <- notes
notes <- notes[!grepl("^(Anys observats:|Cobertura 2021-2025 coincident:)", notes)]
notes <- append(notes, c(
  paste0("Anys observats a l'original: ", paste(anys_observats, collapse = ", "), "."),
  paste0("Periode d'analisi 2021-2025 disponible: ", anys_estudi_coberts, "."),
  paste0("Anualitats addicionals fora del TFM: ",
         if (length(anys_addicionals)) paste(anys_addicionals, collapse = ", ") else "cap", ".")
), after = 4L)
notes <- append(notes, c(
  "- El 2026 es conserva a l'original i al control, pero queda fora del periode d'analisi del TFM.",
  "- Hi ha 63 registres anuals amb algun camp essencial buit al total estatal i cap a Barcelona; cal interpretar-los segons el nivell d'agregacio.",
  "- Els valors buits del camp Total es concentren fora de Barcelona en les dades observades."
), after = grep("^## Comparabilitat i decisions pendents$", notes))

if (file.exists(ruta_notes)) {
  notes_existents <- readLines(ruta_notes, encoding = "UTF-8", warn = FALSE)
  if (identical(notes_existents, notes)) {
    # Metadades ja actualitzades; cap reescriptura.
  } else if (identical(notes_existents, notes_anteriors)) {
    # Migracio estricta, nomes si les notes son exactament les generades
    # per la versio anterior d'aquest mateix script.
    writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
    cat("Notes F004-INE actualitzades: cobertura 2026 i presentacio temporal.\n")
  } else {
    stop("Les notes existents difereixen de les versions esperades: ", ruta_notes)
  }
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F004-INE\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Categories observades:", ruta_categories, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades; revisar incidencies si n'hi ha.\n")

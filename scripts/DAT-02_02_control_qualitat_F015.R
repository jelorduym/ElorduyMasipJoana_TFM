# ==========================================
# DAT-02.2 - Control de qualitat de F015
# Font: Open Data BCN - Locals cadastrals segons us i destinacio
# Periode: 2015-2025
# ==========================================

anys <- 2015:2025
carpeta <- "dades/originals/F015"
ruta_registre <- "metadades/registre_procedencia_F015.csv"
noms <- ifelse(
  anys <= 2017,
  paste0(anys, "_Loc_tip_des.csv"),
  paste0(anys, "_Locals_us_desti.csv")
)
rutes <- file.path(carpeta, noms)

camps_antics <- c(
  "Any", "Codi_Districte", "Nom_Districte", "Codi_Barri",
  "Nom_Barri", "Us_del_local", "Nombre"
)
camps_nous <- c(
  "Any", "Codi_districte", "Nom_districte", "Codi_barri",
  "Nom_barri", "Seccio_censal", "Desc_us_desti_principal",
  "Concepte", "Nombre"
)

# 1. Comprovar la integritat dels 11 originals
stopifnot(file.exists(ruta_registre), all(file.exists(rutes)))
registre <- read.csv(
  ruta_registre, colClasses = "character", fileEncoding = "UTF-8-BOM",
  na.strings = character(), check.names = FALSE,
  stringsAsFactors = FALSE
)
stopifnot(
  identical(names(registre), c(
    "id_font", "any", "fitxer", "url", "ruta_local", "md5"
  )),
  nrow(registre) == length(anys),
  identical(registre$id_font, rep("F015", length(anys))),
  identical(registre$any, as.character(anys)),
  identical(registre$fitxer, noms),
  identical(registre$ruta_local, rutes),
  identical(unname(as.character(tools::md5sum(rutes))), registre$md5)
)

# 2. Analitzar cada anualitat sense transformar ni imputar originals
comprovar_any <- function(i) {
  any <- anys[i]
  d <- read.csv(
    rutes[i], colClasses = "character", fileEncoding = "UTF-8-BOM",
    na.strings = character(), check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (nrow(d) == 0L || anyDuplicated(names(d))) {
    stop("Fitxer buit o noms de camps duplicats: ", noms[i])
  }

  antic <- any <= 2017
  esperats <- if (antic) camps_antics else camps_nous
  absents <- setdiff(esperats, names(d))
  if (length(absents)) {
    stop("Camps imprescindibles absents a ", noms[i], ": ",
         paste(absents, collapse = ", "))
  }

  districte <- if (antic) "Codi_Districte" else "Codi_districte"
  barri <- if (antic) "Codi_Barri" else "Codi_barri"
  us <- if (antic) "Us_del_local" else "Desc_us_desti_principal"
  claus <- c("Any", districte, barri,
             if (!antic) "Seccio_censal", us,
             if (!antic) "Concepte")

  buit <- function(x) is.na(x) | trimws(x) == ""
  claus_buides <- Reduce(`|`, lapply(d[claus], buit))
  codis_buits <- Reduce(`|`, lapply(d[c(districte, barri)], buit))
  idx_territori <- !codis_buits
  barris <- unique(d[idx_territori, c(districte, barri), drop = FALSE])
  districtes <- unique(d[[districte]][!buit(d[[districte]])])
  seccions <- if (antic) NA_integer_ else {
    idx <- idx_territori & !buit(d$Seccio_censal)
    nrow(unique(d[idx, c(districte, "Seccio_censal"), drop = FALSE]))
  }

  # Detectar discrepàncies entre l'any del CSV i el camp Any.
  # La incidència coneguda de 2022 es documenta, sense alterar l'original.
  any_incorrecte <- is.na(d$Any) | trimws(d$Any) != as.character(any)
  valors_any_incorrecte <- d$Any[any_incorrecte]
  valors_any_incorrecte[is.na(valors_any_incorrecte) |
                          trimws(valors_any_incorrecte) == ""] <- "(buit)"
  recompte_any_incorrecte <- table(trimws(valors_any_incorrecte))
  detall_any_incorrecte <- paste(
    paste(names(recompte_any_incorrecte), as.integer(recompte_any_incorrecte),
          sep = ": "),
    collapse = "; "
  )

  # Admet formats numèrics habituals sense interpretar-ne la unitat.
  valor <- trimws(d$Nombre)
  numerics <- !is.na(valor) & (
    grepl("^[+-]?[0-9]+([.,][0-9]+)?$", valor) |
      grepl("^[+-]?[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?$", valor) |
      grepl("^[+-]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", valor)
  )
  protegits <- !is.na(valor) & valor == ".."
  guions <- !is.na(valor) & valor == "-"
  buits <- buit(valor)
  altres <- !(numerics | protegits | guions | buits)
  zeros <- numerics & grepl("^[+-]?0([.,]0+)?$", valor)

  taules <- lapply(intersect(
    c("Us_del_local", "Desc_us_desti_principal", "Concepte"),
    names(d)
  ), function(camp) {
    x <- trimws(d[[camp]])
    x[buit(x)] <- "(buit)"
    t <- as.data.frame(table(x), stringsAsFactors = FALSE)
    data.frame(
      any = any, camp = camp,
      categoria = as.character(t$x), registres = as.integer(t$Freq),
      stringsAsFactors = FALSE
    )
  })
  categories <- do.call(rbind, taules)
  rownames(categories) <- NULL

  qualitat <- data.frame(
    any = any,
    esquema = if (antic) "2015-2017" else "2018-2025",
    registres = nrow(d),
    camps = ncol(d),
    ordre_columnes_diferent = !identical(names(d), esperats),
    camps_inesperats = paste(setdiff(names(d), esperats), collapse = "; "),
    any_correcte = !any(any_incorrecte),
    any_discrepants = sum(any_incorrecte),
    valors_any_discrepants = detall_any_incorrecte,
    districtes = length(districtes),
    barris = nrow(barris),
    seccions = seccions,
    categories_us = length(unique(d[[us]][!buit(d[[us]])])),
    conceptes = if (antic) NA_integer_ else
      length(unique(d$Concepte[!buit(d$Concepte)])),
    valors_numerics = sum(numerics),
    valors_protegits = sum(protegits),
    valors_guio = sum(guions),
    valors_zero = sum(zeros),
    valors_buits = sum(buits),
    altres_no_numerics = sum(altres),
    claus_buides = sum(claus_buides),
    claus_duplicades = sum(duplicated(d[claus])),
    altres_simbols = paste(sort(unique(valor[altres])), collapse = "; "),
    stringsAsFactors = FALSE
  )
  stopifnot(
    sum(c(numerics, protegits, guions, buits, altres)) == nrow(d),
    all(vapply(split(categories$registres, categories$camp),
               sum, integer(1)) == nrow(d))
  )
  list(qualitat = qualitat, categories = categories)
}

# 3. Consolidar els resultats i revisar incidències
resultats <- lapply(seq_along(anys), comprovar_any)
qualitat_f015 <- do.call(rbind, lapply(resultats, `[[`, "qualitat"))
categories_f015 <- do.call(rbind, lapply(resultats, `[[`, "categories"))
rownames(qualitat_f015) <- NULL
rownames(categories_f015) <- NULL

stopifnot(
  identical(qualitat_f015$any, anys),
  # Excepció coneguda: un sol registre Any=2021 dins el CSV de 2022.
  # Qualsevol altra discrepància continua aturant el control.
  identical(qualitat_f015$any_discrepants, as.integer(anys == 2022L)),
  identical(
    qualitat_f015$valors_any_discrepants[qualitat_f015$any == 2022L],
    "2021: 1"
  ),
  all(qualitat_f015$valors_numerics + qualitat_f015$valors_protegits +
        qualitat_f015$valors_guio + qualitat_f015$valors_buits +
        qualitat_f015$altres_no_numerics == qualitat_f015$registres)
)

cat("\nDAT-02.2 - CONTROL DE QUALITAT F015\n")
print(qualitat_f015[c(
  "any", "esquema", "registres", "districtes", "barris", "seccions",
  "categories_us", "conceptes", "valors_numerics", "valors_protegits",
  "valors_guio", "valors_buits", "altres_no_numerics",
  "claus_buides", "claus_duplicades"
)], row.names = FALSE)
cat("\nESTRUCTURA I ALTRES VALORS\n")
print(qualitat_f015[c(
  "any", "any_correcte", "any_discrepants", "valors_any_discrepants",
  "ordre_columnes_diferent", "camps_inesperats", "altres_simbols"
)], row.names = FALSE, right = FALSE)
cat("\nCATEGORIES I CONCEPTES OBSERVATS\n")
# Vista acotada; el CSV conserva totes les categories de tots els anys.
mostrar <- categories_f015$camp == "Concepte" |
  categories_f015$any %in% c(2017L, 2018L, 2020L, 2021L, 2025L)
print(categories_f015[mostrar, ], row.names = FALSE, right = FALSE)

cat("\nRESUM DE COMPROVACIONS F015\n")
cat("Registres analitzats:", sum(qualitat_f015$registres), "\n")
cat("Valors numerics:", sum(qualitat_f015$valors_numerics), "\n")
cat("Valors protegits:", sum(qualitat_f015$valors_protegits), "\n")
cat("Guions:", sum(qualitat_f015$valors_guio), "\n")
cat("Valors buits:", sum(qualitat_f015$valors_buits), "\n")
cat("Altres no numerics:", sum(qualitat_f015$altres_no_numerics), "\n")
cat("Registres amb any discrepant:", sum(qualitat_f015$any_discrepants), "\n")
cat("Claus buides:", sum(qualitat_f015$claus_buides), "\n")
cat("Claus duplicades:", sum(qualitat_f015$claus_duplicades), "\n")
cat("MD5 verificats:", length(anys), "de", length(anys), "\n")
cat("Originals conservats sense modificacions.\n")

# ==========================================
# DAT-02.2a - Documentacio de qualitat F015
# Font: Open Data BCN - Locals cadastrals segons us i destinacio
# Periode: 2015-2025
# ==========================================

# 4. Escriure els resultats sense substituir versions diferents
escriure_csv <- function(dades, ruta) {
  temporal <- tempfile(fileext = ".csv")
  on.exit(unlink(temporal))
  write.csv(dades, temporal, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(ruta)) {
    stopifnot(identical(
      readLines(ruta, encoding = "UTF-8", warn = FALSE),
      readLines(temporal, encoding = "UTF-8", warn = FALSE)
    ))
  } else {
    if (!file.copy(temporal, ruta)) stop("No s'ha pogut desar: ", ruta)
  }
}

dir.create("metadades", recursive = TRUE, showWarnings = FALSE)
ruta_qualitat <- "metadades/control_qualitat_F015.csv"
ruta_categories <- "metadades/categories_F015.csv"
escriure_csv(qualitat_f015, ruta_qualitat)
escriure_csv(categories_f015, ruta_categories)

# 5. Documentar resultats, canvis de classificacio i limitacions
anys_amb_incidencies <- qualitat_f015$any[with(qualitat_f015,
                                               ordre_columnes_diferent | nzchar(camps_inesperats) |
                                                 any_discrepants > 0 | valors_buits > 0 | altres_no_numerics > 0 |
                                                 claus_buides > 0 | claus_duplicades > 0
)]
notes <- c(
  "# Control de qualitat - F015",
  "",
  "Font: Open Data BCN - Nombre, superficie i valor dels locals cadastrals segons us i destinacio principal.",
  "Periode: 2015-2025 (11 CSV originals).",
  "",
  "## Estructura i cobertura",
  "",
  "- 2015-2017: fitxers Loc_tip_des; classificacio Us_del_local i camps de barri/districte.",
  "- 2018-2025: fitxers Locals_us_desti; seccio censal, Desc_us_desti_principal i Concepte.",
  "- Les dues estructures no s'han harmonitzat ni considerat directament equivalents.",
  "- Els codis territorials es conserven com a text; no es pressuposa estabilitat geometrica de les seccions.",
  "- La presencia del camp Nombre no implica que tots els registres siguin recomptes de locals: cal interpretar Concepte.",
  "",
  "## Resultats del control",
  "",
  paste0("- ", sum(qualitat_f015$registres), " registres; ",
         sum(qualitat_f015$valors_numerics), " valors amb format numeric reconegut."),
  paste0("- ", sum(qualitat_f015$valors_protegits), " valors protegits (..); ",
         sum(qualitat_f015$valors_guio), " guions; ",
         sum(qualitat_f015$valors_buits), " buits; ",
         sum(qualitat_f015$altres_no_numerics), " altres no numerics."),
  paste0("- ", sum(qualitat_f015$claus_buides), " files amb claus buides i ",
         sum(qualitat_f015$claus_duplicades), " claus duplicades."),
  paste0("- ", sum(qualitat_f015$any_discrepants),
         " registres amb Any diferent de l'any del fitxer."),
  paste0("- 2022_Locals_us_desti.csv: ",
         qualitat_f015$valors_any_discrepants[qualitat_f015$any == 2022L],
         " (un registre amb Any=2021 en un CSV de 2022); 25.872 registres ",
         "amb Any=2022. No es corregeix ni s'atribueix una causa."),
  paste0("- Anys amb incidencies estructurals o de valors/claus: ",
         if (length(anys_amb_incidencies))
           paste(anys_amb_incidencies, collapse = ", ") else "cap" , "."),
  "- Integritat MD5 verificada per a les onze anualitats; originals no modificats.",
  "- Les categories i els conceptes observats es registren sense recodificar-los.",
  "- Les claus duplicades es compten dins de cada esquema, amb els camps disponibles.",
  "",
  "## Comparabilitat i tasques posteriors",
  "",
  "- Canvi metodologic i de classificacio l'any 2018 documentat a l'inventari.",
  "- Reclassificacio d'habitatges d'us turistic l'any 2021 documentada a l'inventari.",
  "- No atribuir diferencies temporals exclusivament a aquests canvis sense analisi addicional.",
  "- No assimilar locals cadastrals d'us Habitatge a habitatges principals ocupats.",
  "- No sumar conceptes que representin magnituds diferents (nombre, superficie, valor).",
  "- Verificar comparabilitat territorial, vigencia de seccions i harmonitzacio de categories en fases posteriors.",
  "- No s'han agregat, imputat ni transformat els valors originals.",
  "",
  "## Fitxers de verificacio",
  "",
  "- metadades/control_qualitat_F015.csv",
  "- metadades/categories_F015.csv",
  "- metadades/registre_procedencia_F015.csv"
)
ruta_notes <- "metadades/notes_qualitat_F015.md"
if (file.exists(ruta_notes)) {
  stopifnot(identical(
    readLines(ruta_notes, encoding = "UTF-8", warn = FALSE), notes
  ))
} else {
  writeLines(enc2utf8(notes), ruta_notes, useBytes = TRUE)
}

cat("\nDOCUMENTACIO F015\n")
cat("Control de qualitat:", ruta_qualitat, "\n")
cat("Categories observades:", ruta_categories, "\n")
cat("Notes metodologiques:", ruta_notes, "\n")
cat("Registre de procedencia modificat: NO\n")
cat("Validacio i documentacio completades; revisar incidencies si n'hi ha.\n")

# DAT-03.3a - Harmonitzacio demografica F001
# Barcelona | 2015-2025

anys <- 2015:2025

territori <- c(
  "Codi_Districte", "Codi_Barri", "AEB"
)

claus <- c(territori, "SEXE", "EDAT_Q")
edats <- as.character(0:20)

preparar_any <- function(any) {

  ruta <- file.path(
    "dades/originals/F001",
    paste0(any, "_pad_mdba_sexe_edat-q.csv")
  )

  d <- read.csv(
    ruta,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )

  # Validar l'estructura de l'original
  stopifnot(
    all(c(claus, "Valor", "Data_Referencia") %in% names(d)),
    !anyNA(d[c(claus, "Valor")]),
    !anyDuplicated(d[claus]),
    setequal(unique(d$SEXE), c("1", "2")),
    all(d$EDAT_Q %in% c(edats, "21")),
    all(grepl("^[0-9]+$|^\\.\\.$", d$Valor)),
    identical(
      unique(d$Data_Referencia),
      sprintf("%d-01-01", any)
    )
  )

  territoris <- unique(d[territori])
  stopifnot(nrow(territoris) == 233L)

  # Generar les combinacions esperades
  graella <- merge(
    territoris,
    expand.grid(
      SEXE = c("1", "2"),
      EDAT_Q = edats,
      stringsAsFactors = FALSE
    ),
    by = NULL
  )

  # Conservar els registres publicats
  habituals <- d[
    d$EDAT_Q %in% edats,
    c(claus, "Valor")
  ]

  z <- merge(
    graella,
    habituals,
    by = claus,
    all.x = TRUE,
    sort = FALSE
  )

  stopifnot(nrow(z) == 9786L)

  # Conservar separadament l'edat No consta
  no_consta <- d[
    d$EDAT_Q == "21",
    c(claus, "Valor")
  ]

  z <- rbind(z, no_consta)

  # Diferenciar observacions i dades no disponibles
  z$estat_valor <- ifelse(
    is.na(z$Valor),
    "absent",
    ifelse(
      z$Valor == "..",
      "protegit",
      "observat"
    )
  )

  z$valor <- suppressWarnings(as.numeric(z$Valor))
  z$any <- any

  z <- z[
    , c("any", claus, "valor", "estat_valor")
  ]

  stopifnot(
    !anyDuplicated(z[c("any", claus)]),
    all(is.na(z$valor[z$estat_valor != "observat"])),
    all(!is.na(z$valor[z$estat_valor == "observat"])),
    sum(z$estat_valor != "absent") == nrow(d)
  )

  z[order(
    z$Codi_Districte,
    z$Codi_Barri,
    z$AEB,
    z$SEXE,
    as.integer(z$EDAT_Q)
  ), ]
}

# Harmonitzar les onze anualitats
f001_harmonitzada <- do.call(
  rbind,
  lapply(anys, preparar_any)
)

# Resum de qualitat per anualitat
resum <- as.data.frame.matrix(
  table(
    f001_harmonitzada$any,
    factor(
      f001_harmonitzada$estat_valor,
      levels = c("observat", "protegit", "absent")
    )
  )
)

resum$any <- as.integer(rownames(resum))
resum <- resum[
  , c("any", "observat", "protegit", "absent")
]

# Validacions globals amb DAT-02.6
stopifnot(
  nrow(f001_harmonitzada) == 107649L,
  sum(resum$protegit) == 4181L,
  sum(resum$absent) == 2069L,
  sum(resum$observat + resum$protegit) == 105580L,
  sum(f001_harmonitzada$EDAT_Q == "21") == 3L
)

cat("\nVALIDACIO DAT-03.3a - HARMONITZACIO F001\n")
print(resum, row.names = FALSE)

cat("\nRESUM GLOBAL\n")
cat("Registres harmonitzats:",
    nrow(f001_harmonitzada), "\n")
cat("Valors observats:",
    sum(resum$observat), "\n")
cat("Valors protegits:",
    sum(resum$protegit), "\n")
cat("Combinacions absents:",
    sum(resum$absent), "\n")
cat("Registres No consta:",
    sum(f001_harmonitzada$EDAT_Q == "21"), "\n")
cat("Validacio completada correctament.\n")


# DAT-03.3a - Desament de les dades harmonitzades

ruta_sortida <- paste0(
  "dades/intermedies/",
  "F001_harmonitzada_2015_2025.rds"
)

dir.create(
  dirname(ruta_sortida),
  recursive = TRUE,
  showWarnings = FALSE
)

# Evitar sobreescriure resultats diferents
if (file.exists(ruta_sortida)) {
  stopifnot(
    identical(readRDS(ruta_sortida), f001_harmonitzada)
  )
} else {
  saveRDS(f001_harmonitzada, ruta_sortida)
}

# Verificar el fitxer desat
stopifnot(
  identical(readRDS(ruta_sortida), f001_harmonitzada)
)

cat("\nDESAMENT DAT-03.3a\n")
cat("Fitxer:", ruta_sortida, "\n")
cat("Registres:", nrow(readRDS(ruta_sortida)), "\n")
cat("Lectura i integritat: correctes\n")

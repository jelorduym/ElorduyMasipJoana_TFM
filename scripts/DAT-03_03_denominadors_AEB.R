# DAT-03.3b - Denominadors demografics per AEB (2015-2025)
# F001-DEN: total; F001-DEN-SEX: dones (1) i homes (2).
# "total" es una categoria derivada per facilitar l'us dels denominadors.
# No modifica els fitxers originals ni el registre de procedencia.

local({
  anys <- 2015:2025
  territori <- c("Codi_Districte", "Codi_Barri", "AEB")
  clau_seccio <- c("Data_Referencia", territori, "Seccio_Censal")
  ruta_registre <- "metadades/registre_procedencia_denominadors.csv"
  ruta_sortida <- "dades/intermedies/F001_denominadors_AEB_2015_2025.rds"

  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }

  if (!file.exists(ruta_registre)) stop("Falta el registre: ", ruta_registre)
  registre <- llegir_csv(ruta_registre)
  stopifnot(
    identical(names(registre), c("id_font", "any", "fitxer", "url",
                                 "ruta_local", "md5")),
    nrow(registre) == 22L,
    !anyNA(registre),
    !anyDuplicated(registre[c("any", "id_font")]),
    all(table(registre$any, registre$id_font) == 1L),
    setequal(registre$any, as.character(anys)),
    setequal(registre$id_font, c("F001-DEN", "F001-DEN-SEX"))
  )

  llegir_font <- function(any, font) {
    fila <- registre[registre$any == as.character(any) &
                       registre$id_font == font, , drop = FALSE]
    stopifnot(nrow(fila) == 1L)
    ruta <- fila$ruta_local
    if (!file.exists(ruta)) stop("Falta l'original: ", ruta)
    if (!identical(unname(tools::md5sum(ruta)), fila$md5)) {
      stop("MD5 diferent del registre: ", ruta)
    }
    llegir_csv(ruta)
  }

  preparar_any <- function(any) {
    total <- llegir_font(any, "F001-DEN")
    sexe <- llegir_font(any, "F001-DEN-SEX")

    stopifnot(
      all(c(clau_seccio, "Valor") %in% names(total)),
      all(c(clau_seccio, "SEXE", "Valor") %in% names(sexe)),
      nrow(total) == 1068L,
      nrow(sexe) == 2136L,
      !anyNA(total[c(clau_seccio, "Valor")]),
      !anyNA(sexe[c(clau_seccio, "SEXE", "Valor")]),
      !anyDuplicated(total[clau_seccio]),
      !anyDuplicated(sexe[c(clau_seccio, "SEXE")]),
      identical(unique(total$Data_Referencia), sprintf("%d-01-01", any)),
      identical(unique(sexe$Data_Referencia), sprintf("%d-01-01", any)),
      setequal(unique(sexe$SEXE), c("1", "2")),
      all(grepl("^[0-9]+$", total$Valor)),
      all(grepl("^[0-9]+$", sexe$Valor))
    )

    # Agregar les seccions censals a AEB, sense inferir valors protegits.
    t <- aggregate(as.numeric(total$Valor), by = total[territori], FUN = sum)
    s <- aggregate(as.numeric(sexe$Valor),
                   by = sexe[c(territori, "SEXE")], FUN = sum)
    names(t)[ncol(t)] <- "poblacio"
    names(s)[ncol(s)] <- "poblacio"

    # Contrast independent: total oficial = dones + homes a cada AEB.
    suma_sexes <- aggregate(s$poblacio, by = s[territori], FUN = sum)
    names(suma_sexes)[ncol(suma_sexes)] <- "poblacio_sexes"
    contrast <- merge(t, suma_sexes, by = territori, all = TRUE)
    stopifnot(
      nrow(t) == 233L,
      nrow(s) == 466L,
      nrow(contrast) == 233L,
      !anyNA(contrast),
      all(contrast$poblacio == contrast$poblacio_sexes),
      all(t$poblacio >= 0),
      all(s$poblacio >= 0)
    )

    t$SEXE <- "total"
    t$id_font <- "F001-DEN"
    s$id_font <- "F001-DEN-SEX"
    z <- rbind(s, t[c(territori, "SEXE", "poblacio", "id_font")])
    z$any <- any
    z[c("any", territori, "SEXE", "poblacio", "id_font")]
  }

  denominadors <- do.call(rbind, lapply(anys, preparar_any))
  denominadors <- denominadors[
    order(denominadors$any, denominadors$Codi_Districte,
          denominadors$Codi_Barri, denominadors$AEB,
          match(denominadors$SEXE, c("1", "2", "total"))),
    , drop = FALSE
  ]
  rownames(denominadors) <- NULL

  claus <- c("any", territori, "SEXE")
  tab <- table(denominadors$any, denominadors$SEXE)
  stopifnot(
    nrow(denominadors) == 7689L,
    !anyDuplicated(denominadors[claus]),
    identical(sort(colnames(tab)), c("1", "2", "total")),
    all(tab == 233L),
    all(is.finite(denominadors$poblacio)),
    all(denominadors$poblacio == floor(denominadors$poblacio))
  )

  # No substituir un resultat previ si el contingut es diferent.
  dir.create(dirname(ruta_sortida), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(ruta_sortida)) {
    if (!identical(readRDS(ruta_sortida), denominadors)) {
      stop("El resultat existent es diferent: ", ruta_sortida)
    }
  } else {
    saveRDS(denominadors, ruta_sortida)
  }
  stopifnot(identical(readRDS(ruta_sortida), denominadors))

  cat("\nVALIDACIO DAT-03.3b - DENOMINADORS PER AEB\n")
  print(data.frame(any = as.integer(rownames(tab)),
                   dones = tab[, "1"], homes = tab[, "2"],
                   total = tab[, "total"]), row.names = FALSE)
  cat("\nRegistres:", nrow(denominadors), "\n")
  cat("Recursos originals amb MD5 verificat: 22 de 22\n")
  cat("Discrepancies per AEB: 0\n")
  cat("Fitxer:", ruta_sortida, "\n")
  cat("Lectura i integritat: correctes\n")
  cat("Validacio completada correctament.\n")
})

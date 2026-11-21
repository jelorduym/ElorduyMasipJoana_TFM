# DAT-03.2 - Descarrega i validació de denominadors demogràfics
# Fonts: F001-DEN (total), F001-DEN-SEX (per sexe); 2015-2025
# El registre de procedència és la referència fixa: no es reescriu.

local({
  anys <- 2015:2025
  ruta_registre <- "metadades/registre_procedencia_denominadors.csv"
  claus_sc <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
                "AEB", "Seccio_Censal")
  claus_aeb <- c("Codi_Districte", "Codi_Barri", "AEB")

  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }

  # 1. Validar el manifest de recursos i empremtes ja documentats.
  if (!file.exists(ruta_registre)) {
    stop("Falta el registre de procedència: ", ruta_registre)
  }
  registre <- llegir_csv(ruta_registre)
  camps <- c("id_font", "any", "fitxer", "url", "ruta_local", "md5")
  stopifnot(
    identical(names(registre), camps),
    nrow(registre) == 22L,
    !anyNA(registre),
    !anyDuplicated(registre[c("id_font", "any")]),
    !anyDuplicated(registre$ruta_local),
    !anyDuplicated(registre$url),
    setequal(registre$any, as.character(anys)),
    setequal(registre$id_font, c("F001-DEN", "F001-DEN-SEX")),
    all(table(registre$any, registre$id_font) == 1L),
    all(grepl("^[0-9a-f]{32}$", registre$md5)),
    all(startsWith(registre$url, "https://"))
  )

  nom_esperat <- paste0(
    registre$any, "_pad_mdbas",
    ifelse(registre$id_font == "F001-DEN-SEX", "_sexe", ""), ".csv"
  )
  stopifnot(
    identical(registre$fitxer, nom_esperat),
    identical(registre$ruta_local,
              file.path("dades/originals", registre$id_font, nom_esperat))
  )

  # 2. Recuperar només originals absents; rebutjar fitxers modificats.
  obtenir_csv <- function(any, font) {
    fila <- registre[registre$any == as.character(any) &
                       registre$id_font == font, , drop = FALSE]
    stopifnot(nrow(fila) == 1L)
    ruta <- fila$ruta_local

    if (!file.exists(ruta)) {
      dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
      temporal <- tempfile(tmpdir = dirname(ruta), fileext = ".csv")
      on.exit(unlink(temporal), add = TRUE)
      estat <- download.file(fila$url, temporal, mode = "wb", quiet = TRUE)
      if (!identical(estat, 0L)) stop("Descàrrega fallida: ", fila$fitxer)
      if (!identical(unname(tools::md5sum(temporal)), fila$md5)) {
        stop("La descàrrega no coincideix amb el MD5 registrat: ", fila$fitxer)
      }
      if (!file.rename(temporal, ruta)) stop("No s'ha pogut desar: ", ruta)
    }

    if (!identical(unname(tools::md5sum(ruta)), fila$md5)) {
      stop("Original diferent del MD5 registrat; no se sobreescriu: ", ruta)
    }
    llegir_csv(ruta)
  }

  id <- function(d, claus) do.call(paste, c(d[claus], sep = "|"))

  # 3. Comprovar totals per secció, codis i correspondència amb F001.
  validar_any <- function(any) {
    total <- obtenir_csv(any, "F001-DEN")
    sexe <- obtenir_csv(any, "F001-DEN-SEX")

    stopifnot(
      all(c(claus_sc, "Valor") %in% names(total)),
      all(c(claus_sc, "SEXE", "Valor") %in% names(sexe)),
      !anyNA(total[c(claus_sc, "Valor")]),
      !anyNA(sexe[c(claus_sc, "SEXE", "Valor")]),
      !anyDuplicated(total[claus_sc]),
      !anyDuplicated(sexe[c(claus_sc, "SEXE")]),
      setequal(unique(sexe$SEXE), c("1", "2")),
      identical(unique(total$Data_Referencia), sprintf("%d-01-01", any)),
      identical(unique(sexe$Data_Referencia), sprintf("%d-01-01", any)),
      all(grepl("^[0-9]+$", total$Valor)),
      all(grepl("^[0-9]+$", sexe$Valor))
    )

    per_seccio <- aggregate(as.numeric(sexe$Valor),
                            by = sexe[claus_sc], FUN = sum)
    names(per_seccio)[ncol(per_seccio)] <- "total_sexe"
    contrast <- merge(total[c(claus_sc, "Valor")], per_seccio,
                      by = claus_sc, all = TRUE)
    stopifnot(
      nrow(contrast) == nrow(total),
      nrow(sexe) == 2L * nrow(total),
      !anyNA(contrast),
      all(as.numeric(contrast$Valor) == contrast$total_sexe)
    )

    f001 <- llegir_csv(file.path(
      "dades/originals/F001", paste0(any, "_pad_mdba_sexe_edat-q.csv")
    ))
    stopifnot(
      all(claus_aeb %in% names(f001)),
      setequal(unique(id(total, claus_aeb)), unique(id(f001, claus_aeb)))
    )

    poblacio <- tapply(as.numeric(sexe$Valor), sexe$SEXE, sum)
    list(
      resum = data.frame(
        any = any, seccions = nrow(total),
        aeb = nrow(unique(total[claus_aeb])),
        barris = nrow(unique(total[claus_aeb[1:2]])),
        districtes = length(unique(total$Codi_Districte)),
        dones = unname(poblacio["1"]), homes = unname(poblacio["2"]),
        total = sum(as.numeric(total$Valor)), discrepancies = 0L
      ),
      assignacions = total[c("Codi_Districte", "Seccio_Censal",
                             "Codi_Barri", "AEB")]
    )
  }

  resultats <- lapply(anys, validar_any)
  resum <- do.call(rbind, lapply(resultats, `[[`, "resum"))

  # 4. Comprovar estabilitat dels codis i les assignacions (no geometries).
  referencia <- resultats[[1]]$assignacions
  claus_id <- c("Codi_Districte", "Seccio_Censal")
  stopifnot(!anyDuplicated(referencia[claus_id]))
  for (resultat in resultats) {
    d <- resultat$assignacions
    pos <- match(id(referencia, claus_id), id(d, claus_id))
    stopifnot(
      nrow(d) == nrow(referencia),
      !anyNA(pos),
      identical(id(d[pos, , drop = FALSE], c("Codi_Barri", "AEB")),
                id(referencia, c("Codi_Barri", "AEB")))
    )
  }
  stopifnot(
    nrow(resum) == 11L,
    all(resum$seccions == 1068L),
    all(resum$aeb == 233L),
    all(resum$barris == 73L),
    all(resum$districtes == 10L),
    all(resum$dones + resum$homes == resum$total)
  )

  cat("\nVALIDACIÓ FINAL DAT-03.2 - DENOMINADORS\n")
  print(resum, row.names = FALSE)
  cat("Recursos i MD5 verificats:", nrow(registre), "de 22\n")
  cat("Discrepàncies totals: 0\n")
  cat("Codis i assignacions territorials 2015-2025: coherents\n")
  cat("Registre de procedència modificat: NO\n")
  cat("Validació completada correctament.\n")
})

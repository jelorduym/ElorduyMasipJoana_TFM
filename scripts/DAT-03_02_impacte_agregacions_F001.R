# DAT-03.2a - Impacte de valors protegits i combinacions absents
# F001 | AEB, barri i districte | 2015-2025
# "Complet" exigeix totes les cel·les 0-20 i cap valor protegit.
# EDAT_Q = 21 (No consta) queda fora d'aquest diagnòstic.

local({
  anys <- 2015:2025
  territori <- c("Codi_Districte", "Codi_Barri", "AEB")
  nivells <- list(AEB = territori, Barri = territori[1:2],
                  Districte = territori[1])
  grups <- list("0-89" = as.character(0:17),
                "90+" = as.character(18:20),
                "0-100+" = as.character(0:20))

  analitzar_nivell <- function(d, any, nivell, claus) {
    territoris <- unique(d[territori])
    escala <- aggregate(rep.int(1L, nrow(territoris)),
                        by = territoris[claus], FUN = sum)
    names(escala)[ncol(escala)] <- "n_aeb"

    do.call(rbind, lapply(names(grups), function(grup) {
      sub <- d[d$EDAT_Q %in% grups[[grup]], , drop = FALSE]
      dades <- aggregate(
        data.frame(observades = rep.int(1L, nrow(sub)),
                   protegides = as.integer(sub$Valor == "..")),
        by = sub[claus], FUN = sum
      )
      z <- merge(escala, dades, by = claus, all.x = TRUE)
      z$observades[is.na(z$observades)] <- 0L
      z$protegides[is.na(z$protegides)] <- 0L
      z$absents <- z$n_aeb * 2L * length(grups[[grup]]) - z$observades
      stopifnot(all(z$absents >= 0))

      incompletes <- z$absents > 0 | z$protegides > 0
      data.frame(
        any = any, nivell = nivell, grup = grup,
        unitats = nrow(z), completes = sum(!incompletes),
        amb_absents = sum(z$absents > 0),
        amb_protegits = sum(z$protegides > 0),
        incompletes = sum(incompletes)
      )
    }))
  }

  analitzar_any <- function(any) {
    ruta <- file.path("dades/originals/F001",
                      paste0(any, "_pad_mdba_sexe_edat-q.csv"))
    d <- read.csv(ruta, colClasses = "character",
                  fileEncoding = "UTF-8-BOM", na.strings = character(),
                  check.names = FALSE)
    claus <- c(territori, "SEXE", "EDAT_Q")
    stopifnot(
      all(c(claus, "Valor") %in% names(d)),
      !anyNA(d[c(claus, "Valor")]),
      !anyDuplicated(d[claus]),
      setequal(unique(d$SEXE), c("1", "2")),
      all(d$EDAT_Q %in% as.character(0:21)),
      all(d$Valor == ".." | grepl("^[0-9]+$", d$Valor))
    )
    d <- d[d$EDAT_Q %in% as.character(0:20), , drop = FALSE]
    stopifnot(nrow(unique(d[territori])) == 233L)
    do.call(rbind, lapply(names(nivells), function(nivell) {
      analitzar_nivell(d, any, nivell, nivells[[nivell]])
    }))
  }

  resum_any <- do.call(rbind, lapply(anys, analitzar_any))
  resum_global <- aggregate(
    cbind(unitats, completes, amb_absents, amb_protegits, incompletes) ~
      nivell + grup,
    data = resum_any, FUN = sum
  )
  resum_global <- resum_global[
    order(match(resum_global$nivell, names(nivells)),
          match(resum_global$grup, names(grups))), , drop = FALSE
  ]
  stopifnot(
    nrow(resum_any) == 99L,
    all(resum_any$completes + resum_any$incompletes == resum_any$unitats),
    all(resum_global$completes + resum_global$incompletes ==
          resum_global$unitats)
  )

  cat("\nVALIDACIÓ FINAL DAT-03.2 - IMPACTE D'AGREGACIONS\n")
  print(resum_global, row.names = FALSE)
  cat("\nCOMPARACIÓ 2015 I 2025 - 0-100+\n")
  print(subset(resum_any, any %in% c(2015, 2025) & grup == "0-100+"),
        row.names = FALSE)
  cat("Validació completada correctament.\n")
})

# ============================================================
# ANA-03.1 - Fluxos residencials i contrast per sexe
# Font F009, 2015-2025. Deu districtes de Barcelona.
# Entrades: matriu OD INT-01.5 i indicadors D5 IND-01.2.
# Moviments registrats, no persones uniques; no causalitat.
# No modifica originals, metadades existents ni resultats previs.
# ============================================================

local({
  anys <- 2015:2025
  rutes <- c(
    od = "dades/intermedies/INT-01_05_fluxos_D5_origen_desti_sexe.rds",
    sexe = "resultats/taules/IND-01_02_indicadors_D5_districte_sexe.csv",
    districte = "resultats/taules/IND-01_02_indicadors_D5_districte.csv"
  )
  if (!all(file.exists(rutes)))
    stop("Falten entrades: ", paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  llegir <- function(ruta) read.csv(ruta, fileEncoding = "UTF-8-BOM",
                                   stringsAsFactors = FALSE, check.names = FALSE)
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  od <- readRDS(rutes["od"])
  ds <- llegir(rutes["sexe"])
  d <- llegir(rutes["districte"])
  od$any <- as.integer(od$any)
  ds$any <- as.integer(ds$any)
  d$any <- as.integer(d$any)
  od$Codi_Districte_baixa <- codi2(od$Codi_Districte_baixa)
  od$Codi_Districte_alta <- codi2(od$Codi_Districte_alta)
  od$SEXE <- as.character(od$SEXE)
  ds$SEXE <- as.character(ds$SEXE)
  ds$Codi_Districte <- codi2(ds$Codi_Districte)
  d$Codi_Districte <- codi2(d$Codi_Districte)
  codis <- sprintf("%02d", 1:10)
  clau <- function(x, camps) do.call(paste, c(x[camps], sep = "|"))
  k_od <- c("any", "Codi_Districte_baixa", "Codi_Districte_alta", "SEXE")
  k_ds <- c("any", "Codi_Districte", "SEXE")
  k_d <- c("any", "Codi_Districte")
  stopifnot(nrow(od) == 2200L, nrow(ds) == 220L, nrow(d) == 110L,
            !anyDuplicated(clau(od, k_od)), !anyDuplicated(clau(ds, k_ds)),
            !anyDuplicated(clau(d, k_d)),
            setequal(od$any, anys), setequal(ds$any, anys), setequal(d$any, anys),
            setequal(od$Codi_Districte_baixa, codis),
            setequal(od$Codi_Districte_alta, codis),
            setequal(ds$Codi_Districte, codis), setequal(d$Codi_Districte, codis),
            setequal(od$SEXE, c("1", "2")), setequal(ds$SEXE, c("1", "2")),
            all(table(od$any, od$SEXE) == 100L),
            all(table(ds$any, ds$SEXE) == 10L), all(table(d$any) == 10L),
            all(is.finite(od$canvis_domicili) & od$canvis_domicili >= 0))
  mesures <- c("entrades_altres_districtes", "sortides_altres_districtes",
               "canvis_dins_districte", "saldo_interdistrital")
  taxes <- paste0(mesures, "_per_1000_habitants")
  stopifnot(all(c(mesures, taxes, "Nom_Districte") %in% names(ds)),
            all(c(mesures, taxes, "Nom_Districte") %in% names(d)),
            all(vapply(ds[c(mesures, taxes)], function(x) all(is.finite(x)), logical(1))),
            all(vapply(d[c(mesures, taxes)], function(x) all(is.finite(x)), logical(1))))
  diagonal <- od$Codi_Districte_baixa == od$Codi_Districte_alta
  stopifnot(sum(diagonal) == 220L)

  # Contrast dels recomptes distritals contra la matriu OD.
  contrast <- function(z, camp, diag) {
    x <- od[diag, , drop = FALSE]
    g <- aggregate(x$canvis_domicili, by = x[c("any", camp, "SEXE")], FUN = sum)
    names(g) <- c(k_ds, "valor")
    pos <- match(clau(ds, k_ds), clau(g, k_ds))
    stopifnot(nrow(g) == 220L, !anyNA(pos), all(ds[[z]] == g$valor[pos]))
  }
  contrast(mesures[1], "Codi_Districte_alta", !diagonal)
  contrast(mesures[2], "Codi_Districte_baixa", !diagonal)
  contrast(mesures[3], "Codi_Districte_baixa", diagonal)
  stopifnot(all(ds[[mesures[4]]] == ds[[mesures[1]]] - ds[[mesures[2]]]),
            all(tapply(ds[[mesures[4]]], list(ds$any, ds$SEXE), sum) == 0))
  suma_sexes <- aggregate(ds[mesures], by = ds[k_d], FUN = sum)
  pos <- match(clau(d, k_d), clau(suma_sexes, k_d))
  stopifnot(!anyNA(pos))
  for (m in mesures) stopifnot(all(d[[m]] == suma_sexes[[m]][pos]))

  # Etiquetes de F009: capcalera Dona, Home; INT-01.5 codifica 1, 2.
  etiqueta <- c("1" = "Dona", "2" = "Home", "total" = "Total")
  # Ciutat: cada trasllat es compta una vegada a la matriu OD.
  # No sumar entrades + sortides per calcular moviments de ciutat.
  ciutat <- do.call(rbind, lapply(anys, function(a) {
    do.call(rbind, lapply(c("1", "2", "total"), function(sx) {
      ok <- od$any == a & (sx == "total" | od$SEXE == sx)
      entre <- sum(od$canvis_domicili[ok & !diagonal])
      dins <- sum(od$canvis_domicili[ok & diagonal])
      total <- entre + dins
      stopifnot(total > 0)
      data.frame(any = a, SEXE = sx, sexe_etiqueta = unname(etiqueta[sx]),
                 canvis_entre_districtes = entre, canvis_dins_districtes = dins,
                 canvis_totals = total, pct_entre_districtes = 100 * entre / total,
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(ciutat) <- NULL
  stopifnot(nrow(ciutat) == 33L)
  c15 <- ciutat[ciutat$any == 2015L & ciutat$SEXE == "total", ]
  c25 <- ciutat[ciutat$any == 2025L & ciutat$SEXE == "total", ]
  stopifnot(c15$canvis_entre_districtes == 47699,
            c15$canvis_dins_districtes == 51117,
            c25$canvis_entre_districtes == 50735,
            c25$canvis_dins_districtes == 38344)

  # Canvi 2015-2025 de les taxes per sexe; denominadors especifics
  # ja calculats a IND-01.2 (poblacio de referencia del mateix any).
  canvis_sexe <- ds[ds$any == 2015L, c("Codi_Districte", "Nom_Districte", "SEXE")]
  canvis_sexe <- canvis_sexe[order(canvis_sexe$Codi_Districte, canvis_sexe$SEXE), ]
  p15 <- match(paste(canvis_sexe$Codi_Districte, canvis_sexe$SEXE),
               paste(ds$Codi_Districte[ds$any == 2015L], ds$SEXE[ds$any == 2015L]))
  p25 <- match(paste(canvis_sexe$Codi_Districte, canvis_sexe$SEXE),
               paste(ds$Codi_Districte[ds$any == 2025L], ds$SEXE[ds$any == 2025L]))
  stopifnot(!anyNA(p15), !anyNA(p25), nrow(canvis_sexe) == 20L)
  canvis_sexe$sexe_etiqueta <- unname(etiqueta[canvis_sexe$SEXE])
  for (m in taxes) {
    x <- ds[[m]][ds$any == 2015L][p15]
    y <- ds[[m]][ds$any == 2025L][p25]
    canvis_sexe[[paste0(m, "_2015")]] <- x
    canvis_sexe[[paste0(m, "_2025")]] <- y
    canvis_sexe[[paste0(m, "_delta")]] <- y - x
  }

  # Parelles OD: recompte i proporcio sobre TOTS els moviments registrats
  # amb aquell districte d'origen (inclosa diagonal), per sexe i total.
  od_tot <- aggregate(od["canvis_domicili"],
                      by = od[k_od[1:3]], FUN = sum)
  od_tot$SEXE <- "total"
  tot <- rbind(od[c(k_od, "canvis_domicili")],
               od_tot[c(k_od, "canvis_domicili")])
  denominadors <- aggregate(tot["canvis_domicili"],
    by = tot[c("any", "Codi_Districte_baixa", "SEXE")], FUN = sum)
  kc <- c("any", "Codi_Districte_baixa", "SEXE")
  pos <- match(clau(tot, kc), clau(denominadors, kc))
  stopifnot(!anyNA(pos), all(denominadors$canvis_domicili > 0))
  tot$pct_moviments_origen <- 100 * tot$canvis_domicili / denominadors$canvis_domicili[pos]
  stopifnot(all(abs(tapply(tot$pct_moviments_origen, clau(tot, kc), sum) - 100) < 1e-8))
  a <- tot[tot$any == 2015L, ]
  b <- tot[tot$any == 2025L, ]
  k <- k_od[-1L]
  b <- b[match(clau(a, k), clau(b, k)), ]
  stopifnot(nrow(a) == 300L, identical(clau(a, k), clau(b, k)))
  parelles <- a[k]
  noms <- setNames(d$Nom_Districte[d$any == 2025L],
                   d$Codi_Districte[d$any == 2025L])
  parelles$origen <- unname(noms[a$Codi_Districte_baixa])
  parelles$desti <- unname(noms[a$Codi_Districte_alta])
  parelles$sexe_etiqueta <- unname(etiqueta[a$SEXE])
  parelles$tipus_moviment <- ifelse(a$Codi_Districte_baixa == a$Codi_Districte_alta,
                                    "mateix_districte", "entre_districtes")
  parelles$moviments_2015 <- a$canvis_domicili
  parelles$moviments_2025 <- b$canvis_domicili
  parelles$delta_moviments <- b$canvis_domicili - a$canvis_domicili
  parelles$pct_origen_2015 <- a$pct_moviments_origen
  parelles$pct_origen_2025 <- b$pct_moviments_origen
  parelles$delta_pct_origen_pp <- b$pct_moviments_origen - a$pct_moviments_origen
  stopifnot(!anyNA(parelles))

  escriure <- function(x, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    write.csv(x, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      if (!identical(readLines(tmp, encoding = "UTF-8", warn = FALSE),
                     readLines(ruta, encoding = "UTF-8", warn = FALSE)))
        stop("Fitxer existent diferent: ", ruta)
    } else if (!file.copy(tmp, ruta)) stop("Error escrivint: ", ruta)
  }
  sortides <- list(
    "resultats/taules/ANA-03_01_evolucio_mobilitat_ciutat_sexe.csv" = ciutat,
    "resultats/taules/ANA-03_01_canvis_taxes_districtes_sexe.csv" = canvis_sexe,
    "resultats/taules/ANA-03_01_canvis_origen_desti_sexe.csv" = parelles
  )
  for (ruta in names(sortides)) escriure(sortides[[ruta]], ruta)

  cat("ANA-03.1 - FLUXOS RESIDENCIALS I SEXE\n")
  print(ciutat[ciutat$SEXE == "total", ], row.names = FALSE, digits = 5)
  cat("\n2015 I 2025 PER SEXE\n")
  print(ciutat[ciutat$any %in% c(2015L, 2025L), ], row.names = FALSE, digits = 5)
  cat("\nCANVIS TAXA DE SALDO INTERDISTRICTAL PER SEXE\n")
  print(canvis_sexe[c("Nom_Districte", "sexe_etiqueta",
       "saldo_interdistrital_per_1000_habitants_2015",
       "saldo_interdistrital_per_1000_habitants_2025",
       "saldo_interdistrital_per_1000_habitants_delta")],
       row.names = FALSE, digits = 5)
  cat("\nFLUXOS INTERDISTRICTALS AMB MAJOR AUGMENT ABSOLUT (TOTAL)\n")
  x <- parelles[parelles$SEXE == "total" &
                  parelles$tipus_moviment == "entre_districtes", ]
  print(head(x[order(-x$delta_moviments, x$Codi_Districte_baixa,
                     x$Codi_Districte_alta),
                 c("origen", "desti", "moviments_2015",
                   "moviments_2025", "delta_moviments")], 5L), row.names = FALSE)
  cat("\nSORTIDES:\n", paste(names(sortides), collapse = "\n"), "\n", sep = "")
  cat("Moviments, no persones uniques; no inclou trasllats amb altres municipis.\n")
  cat("Sense imputacions ni modificacions dels resultats previs.\n")
})

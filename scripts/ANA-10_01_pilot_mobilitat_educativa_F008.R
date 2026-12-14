# ============================================================
# ANA-10.1 - Pilot de mobilitat educativa F008 (i contrast F009)
# Projecte: TFM Barcelona 2015-2025
# Escala: districte d'origen x districte de destinacio x any
# F008: nomes les 3 categories amb 100% de cel.les numeriques.
# Sense imputacio, sense taxes i sense confondre fluxos i estocs.
# Execucio: des de l'arrel del projecte; sessio R neta.
# No altera cap script ni taula existent de M3.
# ============================================================

local({
  anys <- 2015:2025
  ruta_f008 <- list.files("dades/originals/F008", pattern = "\\.zip$",
                          full.names = TRUE)
  ruta_f009 <- list.files("dades/originals/F009", pattern = "\\.zip$",
                          full.names = TRUE)
  stopifnot(length(ruta_f008) == 1L, length(ruta_f009) == 1L)

  llegir_taula <- function(ruta, n_categories) {
    arxius <- utils::unzip(ruta, list = TRUE)$Name
    nom_csv <- arxius[basename(arxius) == "Taula estadistica.csv"]
    stopifnot(length(nom_csv) == 1L)
    # La taula original es CP1252 (0x92 = apostrof tipografic), no UTF-8.
    # Llegir bytes evita que readLines/strsplit depenguin de la locale de Windows.
    con <- unz(ruta, filename = nom_csv, open = "rb")
    on.exit(close(con), add = TRUE)
    bytes <- readBin(con, what = "raw", n = 5000000L)
    stopifnot(length(bytes) > 0L, length(bytes) < 5000000L)
    text_utf8 <- iconv(rawToChar(bytes), from = "CP1252",
                       to = "UTF-8", sub = NA)
    if (is.na(text_utf8))
      stop("No es pot convertir el CSV des de CP1252 a UTF-8: ", ruta)
    linies <- strsplit(text_utf8, "\n", fixed = TRUE)[[1]]
    linies <- sub("\r$", "", linies)
    stopifnot(length(linies) == 102L)
    cab1 <- strsplit(linies[1], ";", fixed = TRUE)[[1]]
    cab2 <- strsplit(linies[2], ";", fixed = TRUE)[[1]]
    anys_font <- suppressWarnings(as.integer(cab1[-(1:2)]))
    if (anyNA(anys_font) || !all(anys %in% anys_font))
      stop("Capcalera d'anys inesperada en ", ruta, ". Detectats: ",
           paste(anys_font, collapse = ", "))
    stopifnot(length(cab2) == 2L + length(anys_font) * n_categories)
    dades <- utils::read.table(
      text = paste(linies[-(1:2)], collapse = "\n"),
      sep = ";", header = FALSE, quote = "\"", fill = FALSE,
      check.names = FALSE, stringsAsFactors = FALSE,
      colClasses = "character", na.strings = character())
    stopifnot(nrow(dades) == 100L,
              ncol(dades) == 2L + length(anys_font) * n_categories)
    nom_districte <- function(x) trimws(sub(" \\(.*$", "", x))
    baixa <- nom_districte(dades[[1]])
    alta <- nom_districte(dades[[2]])
    stopifnot(length(unique(baixa)) == 10L, length(unique(alta)) == 10L,
              !anyDuplicated(paste(baixa, alta, sep = "|")),
              all(table(baixa) == 10L), all(table(alta) == 10L))
    llista <- lapply(anys, function(any) {
      j <- match(any, anys_font)
      columnes <- 2L + (j - 1L) * n_categories + seq_len(n_categories)
      vals <- as.matrix(dades[, columnes, drop = FALSE])
      etiquetes <- cab2[columnes]
      etiquetes <- trimws(gsub("\u00a0", " ", etiquetes, fixed = TRUE))
      data.frame(any = any,
                 districte_baixa = rep(baixa, each = n_categories),
                 districte_alta = rep(alta, each = n_categories),
                 categoria = rep(etiquetes, times = 100L),
                 valor_publicat = as.vector(t(vals)),
                 stringsAsFactors = FALSE)
    })
    do.call(rbind, llista)
  }

  f008 <- llegir_taula(ruta_f008, 6L)
  f009 <- llegir_taula(ruta_f009, 2L)
  stopifnot(nrow(f008) == 6600L, nrow(f009) == 2200L,
            all(grepl("^[0-9]+$", f009$valor_publicat)))

  # Les 3 categories verificades com a numeriques a DAT-02.2.
  # Les categories 1, 2 i 6 queden EXCLOSES del pilot.
  cats <- unique(f008$categoria)
  stopifnot(length(cats) == 6L,
            grepl("^Batxillerat elemental", cats[3]),
            grepl("^Batxillerat superior", cats[4]),
            grepl("^Estudis universitaris", cats[5]))
  f <- f008[f008$categoria %in% cats[3:5], , drop = FALSE]
  stopifnot(nrow(f) == 3300L,
            all(grepl("^[0-9]+$", f$valor_publicat)),
            all(grepl("^[0-9]+$", f009$valor_publicat)))
  f$nombre <- as.numeric(f$valor_publicat)
  f$categoria <- factor(f$categoria, levels = cats[3:5])
  f$tipus_moviment <- ifelse(f$districte_baixa == f$districte_alta,
                             "Dins districte", "Entre districtes")

  # 1. Composicio de les tres categories, separant diagonal i fluxos.
  resum <- stats::aggregate(
    nombre ~ any + tipus_moviment + categoria, data = f, FUN = sum)
  totals <- stats::aggregate(
    nombre ~ any + tipus_moviment, data = resum, FUN = sum)
  names(totals)[3] <- "total_tres_categories"
  resum <- merge(resum, totals, by = c("any", "tipus_moviment"),
                 all.x = TRUE, sort = FALSE)
  resum$pct_sobre_tres_categories <-
    100 * resum$nombre / resum$total_tres_categories
  resum <- resum[order(resum$any, resum$tipus_moviment,
                       as.integer(resum$categoria)), , drop = FALSE]
  resum$categoria <- as.character(resum$categoria)
  stopifnot(nrow(resum) == 66L)

  # 2. Saldos de moviments ENTRE districtes per titulacio.
  # Un saldo negatiu no prova expulsio ni desplacament involuntari.
  inter <- f[f$tipus_moviment == "Entre districtes", , drop = FALSE]
  entrades <- stats::aggregate(nombre ~ any + districte_alta + categoria,
                                data = inter, FUN = sum)
  sortides <- stats::aggregate(nombre ~ any + districte_baixa + categoria,
                               data = inter, FUN = sum)
  names(entrades) <- c("any", "districte", "categoria", "entrades")
  names(sortides) <- c("any", "districte", "categoria", "sortides")
  saldo <- merge(entrades, sortides,
                 by = c("any", "districte", "categoria"),
                 all = TRUE, sort = FALSE)
  stopifnot(nrow(saldo) == 330L, !anyNA(saldo))
  saldo$saldo <- saldo$entrades - saldo$sortides
  control_saldos <- stats::aggregate(saldo ~ any + categoria, data = saldo,
                                     FUN = sum)
  stopifnot(all(control_saldos$saldo == 0))
  saldo <- saldo[order(saldo$any, saldo$districte,
                       as.integer(saldo$categoria)), , drop = FALSE]
  saldo$categoria <- as.character(saldo$categoria)

  # 3. Contrast numerico amb F009. NO prova identitat d'universos.
  f009$nombre <- as.numeric(f009$valor_publicat)
  t008 <- stats::aggregate(nombre ~ any + districte_baixa + districte_alta,
                           data = f, FUN = sum)
  t009 <- stats::aggregate(nombre ~ any + districte_baixa + districte_alta,
                           data = f009, FUN = sum)
  names(t008)[4] <- "suma_tres_categories_F008"
  names(t009)[4] <- "suma_dos_sexes_F009"
  parelles <- merge(t008, t009,
                   by = c("any", "districte_baixa", "districte_alta"),
                   all = TRUE)
  stopifnot(nrow(parelles) == 1100L, !anyNA(parelles),
            all(parelles$suma_tres_categories_F008 <=
                  parelles$suma_dos_sexes_F009))
  contrasts <- stats::aggregate(
    cbind(suma_tres_categories_F008, suma_dos_sexes_F009) ~ any,
    data = parelles, FUN = sum)
  contrasts$quocient_tres_F008_sobre_total_F009_pct <-
    100 * contrasts$suma_tres_categories_F008 /
          contrasts$suma_dos_sexes_F009
  contrasts$n_parelles_comparades <- 100L
  stopifnot(nrow(contrasts) == 11L)

  escriure_csv_segur <- function(d, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    temporal <- tempfile("ANA10_01_", tmpdir = dirname(ruta),
                         fileext = ".csv")
    on.exit(unlink(temporal), add = TRUE)
    utils::write.csv(d, temporal, row.names = FALSE,
                     fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      sumes <- unname(as.character(tools::md5sum(c(ruta, temporal))))
      if (!identical(sumes[1], sumes[2]))
        stop("La sortida ja existeix i es diferent; no es sobreescriu: ", ruta)
    } else if (!file.rename(temporal, ruta)) {
      stop("No es pot escriure: ", ruta)
    }
  }
  p1 <- "resultats/taules/ANA-10_01_F008_categories_anuals.csv"
  p2 <- "resultats/taules/ANA-10_01_F008_saldos_interdistrictals.csv"
  p3 <- "resultats/taules/ANA-10_01_F008_contrast_F009.csv"
  escriure_csv_segur(resum, p1)
  escriure_csv_segur(saldo, p2)
  escriure_csv_segur(contrasts, p3)

  cat("ANA-10.1 | F008: 3.300 cel.les verificades, 11 anys, 3 categories.\n")
  cat("Separacio dins/entre districtes; saldos per categoria i any = 0 a ciutat.\n")
  print(contrasts[contrasts$any %in% c(2015, 2025), ],
        row.names = FALSE)
  cat("Sortides:\n", p1, "\n", p2, "\n", p3, "\n")
  cat("Advertiment: quocient F008/F009 NO es una taxa\n",
      "ni garanteix mateix univers estadistic. Sense inferencia de desplacament.\n")
})

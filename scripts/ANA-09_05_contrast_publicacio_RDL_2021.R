# ============================================================
# ANA-09.5 - Contrast extern de F003 amb la RDL municipal (2021)
# Projecte: TFM Barcelona 2015-2025
# Diagnòstic de divergències; NO reprodueix ni substitueix
# l'estimador oficial. No s'incorpora a la PCA ni a IND-01.
# Font externa: Ajuntament de Barcelona, OMD (2024),
# La renda de les llars a Barcelona 2021, pàg. 5-6.
# https://ajuntament.barcelona.cat/premsa/wp-content/uploads/2024/05/LA-RENDA-DE-LES-LLARS_2021.pdf
# Executar des de l'arrel del projecte, en una sessió neta.
# ============================================================

local({
  arxiu <- "resultats/taules/ANA-09_02_F003_renda_ponderada_anual.csv"
  stopifnot(file.exists(arxiu))
  d <- utils::read.csv(arxiu, fileEncoding = "UTF-8-BOM",
                       stringsAsFactors = FALSE)
  camps <- c("escala", "any", "Codi_Barri", "Codi_Districte",
             "renda_per_capita_ponderada_nominal_eur")
  stopifnot(all(camps %in% names(d)), nrow(d) == 756L)

  # Xifres NOMINALS publicades per la font municipal de 2021;
  # són cinc exemples documentats, no una taula oficial exhaustiva.
  ref <- data.frame(
    escala = c("ciutat", "districtes", "districtes", "barris", "barris"),
    codi = c(NA_integer_, 1L, 5L, 24L, 55L),
    territori = c("Barcelona", "Ciutat Vella", "Sarrià--Sant Gervasi",
                  "les Tres Torres", "Ciutat Meridiana"),
    renda_municipal_publicada_2021_eur = c(21642, 15157, 32850, 37800, 10929),
    stringsAsFactors = FALSE
  )
  ref$renda_F003_ponderada_2021_eur <- NA_real_
  for (j in seq_len(nrow(ref))) {
    candidat <- which(d$any == 2021L & d$escala == ref$escala[j])
    if (!is.na(ref$codi[j])) {
      camp <- if (ref$escala[j] == "districtes") "Codi_Districte" else "Codi_Barri"
      candidat <- candidat[as.integer(d[[camp]][candidat]) == ref$codi[j]]
    }
    stopifnot(length(candidat) == 1L)
    ref$renda_F003_ponderada_2021_eur[j] <-
      d$renda_per_capita_ponderada_nominal_eur[candidat]
  }
  stopifnot(all(is.finite(ref$renda_F003_ponderada_2021_eur)))
  ref$diferencia_eur <- ref$renda_F003_ponderada_2021_eur -
    ref$renda_municipal_publicada_2021_eur
  ref$diferencia_relativa_pct <- 100 * ref$diferencia_eur /
    ref$renda_municipal_publicada_2021_eur
  stopifnot(any(abs(ref$diferencia_eur) > 1))

  sortida <- "resultats/taules/ANA-09_05_contrast_publicacio_RDL_2021.csv"
  dir.create(dirname(sortida), showWarnings = FALSE, recursive = TRUE)
  tmp <- tempfile("ANA09_05_", tmpdir = dirname(sortida), fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(ref, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  if (file.exists(sortida)) {
    m <- unname(as.character(tools::md5sum(c(sortida, tmp))))
    if (!identical(m[1L], m[2L]))
      stop("Fitxer preexistent diferent, no es reescriu: ", sortida)
  } else if (!file.rename(tmp, sortida)) {
    stop("No es pot escriure: ", sortida)
  }
  cat("ANA-09.5 | Contrast extern RDL municipal 2021: 5 observacions.\n")
  print(ref[, c("territori", "renda_municipal_publicada_2021_eur",
                "renda_F003_ponderada_2021_eur", "diferencia_relativa_pct")],
        row.names = FALSE)
  cat("DIFERÈNCIES observades: valors NO intercanviables.\nSortida: ",sortida,"\n")
})

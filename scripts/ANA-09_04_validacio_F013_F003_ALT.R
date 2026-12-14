# ============================================================
# ANA-09.4 - Validacio contextual F013 i F003 amb F003-ALT (INE)
# Projecte: TFM Barcelona 2015-2025. Prova per M4; no altera M3.
# Metode: (1) contrast de rangs de renda entre districtes,
#         (2) comprovacio d'escales i series, (3) sensibilitat
#         mitjana anual vs desembre en F013.
# Les definicions F003 i F003-ALT NO s'equiparen.
# Execucio: des de l'arrel del projecte, en una sessio neta.
# Depen de ANA-09.1, ANA-09.2 i ANA-09.3 ja executats.
# ============================================================

local({
  llegir <- function(ruta, ...) {
    stopifnot(file.exists(ruta))
    utils::read.csv(ruta, fileEncoding = "UTF-8-BOM",
                    stringsAsFactors = FALSE, check.names = FALSE, ...)
  }
  escriure_csv_segur <- function(d, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile("ANA09_04_", tmpdir = dirname(ruta), fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    utils::write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(ruta)) {
      md <- unname(as.character(tools::md5sum(c(ruta, tmp))))
      if (!identical(md[1], md[2]))
        stop("La sortida ja existeix i es diferent; no es sobreescriu: ", ruta)
    } else if (!file.rename(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }

  r <- llegir("resultats/taules/ANA-09_02_F003_renda_ponderada_anual.csv")
  a <- llegir("resultats/taules/ANA-09_01_F013_serie_anual.csv")
  b <- llegir("resultats/taules/ANA-09_03_contrast_context_D6_barris.csv")
  stopifnot(nrow(r) == 756L, nrow(a) == 924L, nrow(b) == 73L,
            all(2015:2023 %in% r$any),
            !anyDuplicated(as.integer(b$Codi_Barri)))

  # Validacio externa: comparacio descriptiva amb els agregats
  # originals oficials de l'INE (F003-ALT), NO validacio d'igualtat.
  reg <- llegir("metadades/registre_procedencia_F003-ALT.csv")
  stopifnot(nrow(reg) == 1L, reg$id_font[1] == "F003-ALT",
            all(c("ruta_local", "md5") %in% names(reg)),
            file.exists(reg$ruta_local[1]),
            identical(unname(as.character(tools::md5sum(reg$ruta_local[1]))),
                      reg$md5[1]))
  alt <- llegir(reg$ruta_local[1], sep = ";", colClasses = "character",
                na.strings = character())
  stopifnot(all(c("Municipios", "Distritos", "Secciones",
                  "Indicadores de renta media y mediana", "Periodo", "Total") %in% names(alt)))
  alt <- alt[alt$Municipios == "08019 Barcelona" &
             alt[["Indicadores de renta media y mediana"]] ==
             "Renta neta media por persona" &
             alt$Periodo %in% as.character(2015:2023) &
             alt$Secciones == "", , drop = FALSE]
  alt$any <- as.integer(alt$Periodo)
  # INE: el punt dels agregats es un separador de milers.
  alt$valor_ine <- suppressWarnings(as.numeric(
    gsub(".", "", alt$Total, fixed = TRUE)))
  stopifnot(nrow(alt) == 99L, all(is.finite(alt$valor_ine)),
            sum(alt$Distritos == "") == 9L)

  comp <- do.call(rbind, lapply(2015:2023, function(y) {
    ciutat_f <- r[r$escala == "ciutat" & r$any == y, , drop = FALSE]
    ciutat_i <- alt[alt$Distritos == "" & alt$any == y, , drop = FALSE]
    dist_f <- r[r$escala == "districtes" & r$any == y, , drop = FALSE]
    dist_i <- alt[alt$Distritos != "" & alt$any == y, , drop = FALSE]
    stopifnot(nrow(ciutat_f) == 1L, nrow(ciutat_i) == 1L,
              nrow(dist_f) == 10L, nrow(dist_i) == 10L)
    cod_ine <- suppressWarnings(as.integer(substr(dist_i$Distritos, 6L, 7L)))
    cod_f <- as.integer(dist_f$Codi_Districte)
    stopifnot(setequal(cod_ine, 1:10), setequal(cod_f, 1:10),
              !anyDuplicated(cod_ine), !anyDuplicated(cod_f))
    r_ine <- dist_i$valor_ine[match(1:10, cod_ine)]
    r_f <- dist_f$renda_per_capita_ponderada_nominal_eur[match(1:10, cod_f)]
    data.frame(any = y,
      renda_F003_ciutat_derivada_eur = ciutat_f$renda_per_capita_ponderada_nominal_eur,
      renda_F003_ALT_INE_ciutat_eur = ciutat_i$valor_ine,
      quocient_ciutat_F003_sobre_INE =
        ciutat_f$renda_per_capita_ponderada_nominal_eur / ciutat_i$valor_ine,
      n_districtes = 10L,
      rho_rangs_districtes_F003_vs_INE = stats::cor(r_f, r_ine, method = "spearman"),
      stringsAsFactors = FALSE)
  }))
  stopifnot(nrow(comp) == 9L,
            all(comp$quocient_ciutat_F003_sobre_INE > 1))

  # Sensibilitat F013: mitjana dels 12 mesos vs valor de desembre.
  at <- a[a$escala == "barris", , drop = FALSE]
  at15 <- at[at$any == 2015, , drop = FALSE]
  at25 <- at[at$any == 2025, , drop = FALSE]
  codi <- function(x) as.integer(x)
  ord15 <- match(codi(b$Codi_Barri), codi(at15$Codi_Barri))
  ord25 <- match(codi(b$Codi_Barri), codi(at25$Codi_Barri))
  stopifnot(nrow(at15) == 73L, nrow(at25) == 73L,
            !anyNA(ord15), !anyNA(ord25),
            !anyDuplicated(codi(at15$Codi_Barri)),
            !anyDuplicated(codi(at25$Codi_Barri)))
  m15 <- at15$pes_atur_mitjana_anual_pct[ord15]
  m25 <- at25$pes_atur_mitjana_anual_pct[ord25]
  d15 <- at15$pes_atur_desembre_pct[ord15]
  d25 <- at25$pes_atur_desembre_pct[ord25]
  l <- b$lloguer_canvi_real_2015_2025_pct
  stopifnot(all(is.finite(c(m15, m25, d15, d25, l))))
  res_s <- data.frame(
    n_barris = 73L,
    rho_2015_mitjana_vs_desembre = stats::cor(m15, d15, method = "spearman"),
    rho_2025_mitjana_vs_desembre = stats::cor(m25, d25, method = "spearman"),
    rho_canvis_mitjana_vs_desembre = stats::cor(m25 - m15, d25 - d15, method = "spearman"),
    rho_canvi_atur_mitjana_vs_canvi_lloguer = stats::cor(m25 - m15, l, method = "spearman"),
    rho_canvi_atur_desembre_vs_canvi_lloguer = stats::cor(d25 - d15, l, method = "spearman"),
    rho_atur_inicial_vs_canvi_atur_2015_2023 =
      stats::cor(b$atur_2015_pct, b$atur_canvi_2015_2023_pp, method = "spearman"),
    rho_renda_inicial_vs_canvi_renda_2015_2023 =
      stats::cor(b$renda_real_2015_eur,
                 b$renda_canvi_real_2015_2023_pct, method = "spearman"),
    stringsAsFactors = FALSE)

  p1 <- "resultats/taules/ANA-09_04_contrast_F003_F003-ALT.csv"
  p2 <- "resultats/taules/ANA-09_04_sensibilitat_F013.csv"
  escriure_csv_segur(comp, p1)
  escriure_csv_segur(res_s, p2)
  cat("ANA-09.4 | F003 vs F003-ALT: 9 anys, 10 districtes + Barcelona.\n")
  print(comp[, c("any", "quocient_ciutat_F003_sobre_INE",
                 "rho_rangs_districtes_F003_vs_INE")], row.names = FALSE)
  cat("F013 | Sensibilitat mitjana anual vs desembre:\n")
  print(res_s, row.names = FALSE)
  cat("Sortides:\n", p1, "\n", p2, "\n")
  cat("Advertiment: F003 i F003-ALT tenen metodologies diferents;\n")
  cat("aquest contrast no implica equivalencia de magnituds ni causalitat.\n")
})

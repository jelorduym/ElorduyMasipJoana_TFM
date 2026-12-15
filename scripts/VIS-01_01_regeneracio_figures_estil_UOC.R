# ====================================================================
# VIS-01.1 - Regeneració de figures amb accessibilitat cromàtica
# REVISIÓ DEL MATEIX SCRIPT: no es crea una versió VIS-01.2.
# Llegir exclusivament els CSV validats i la geometria GEO002.
# Sense alterar dades, llindars d'indicadors ni fonts originals.
# Sortides a resultats/figures/VIS-01/ dins del projecte R.
# Sincronització LaTeX opcional via TFM_LATEX_DIR (configuració local).
# Mapes de nivell: cividis; canvis amb signe: blau-neutre-taronja.
# Línies: contrast reforçat + formes i tipus de traç diferenciats.
# Dependències requerides: ggplot2, sf, jsonlite i viridisLite; ragg és opcional.
# ====================================================================

local({
  # Els projectes R i LaTeX són independents.
  # R genera els PNG dins de resultats/figures/VIS-01/ del projecte actual.
  # Opcionalment es copien al projecte REAL de TeXworks (una altra carpeta).
  # Activar la còpia només quan s'ha definit la ruta personal fora de Git.
  # Exemple en la sessió R: Sys.setenv(TFM_LATEX_DIR = "C:/.../carpeta_latex")
  directori_latex <- trimws(Sys.getenv("TFM_LATEX_DIR", unset = ""))
  sincronitzar_amb_latex <- nzchar(directori_latex)

  necessaris <- c("ggplot2", "sf", "jsonlite", "viridisLite")
  no_instal <- necessaris[!vapply(necessaris, requireNamespace, logical(1), quietly = TRUE)]
  if (length(no_instal)) stop("Falten paquets del projecte: ", paste(no_instal, collapse = ", "))

  rutes <- c(
    anual = "resultats/taules/IND-01_02_indicadors_barris_5_dimensions.csv",
    canvi = "resultats/taules/IND-01_02_variacions_barris_2015_2025.csv",
    d5 = "resultats/taules/IND-01_02_variacions_D5_districtes_2015_2025.csv",
    geo_b = "dades/originals/GEO002/BarcelonaCiutat_Barris.json",
    geo_d = "dades/originals/GEO002/BarcelonaCiutat_Districtes.json",
    reg_geo = "metadades/registre_procedencia_GEO002.csv",
    panell_d2 = "resultats/taules/ANA-01_02_panell_fix_D2.csv",
    bretxes = "resultats/taules/ANA-08_01_bretxa_sexe_resum_anual.csv",
    mobilitat = "resultats/taules/ANA-03_01_evolucio_mobilitat_ciutat_sexe.csv",
    subperiodes = "resultats/taules/ANA-08_01_subperiodes_resum_barris.csv"
  )
  if (!all(file.exists(rutes))) {
    stop("Entrades absents: ", paste(names(rutes)[!file.exists(rutes)], collapse = ", "))
  }
  llegir <- function(ruta) utils::read.csv(
    ruta, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
    check.names = FALSE)
  codi2 <- function(z) {
    z <- trimws(as.character(z))
    stopifnot(all(!is.na(z) & grepl("^[0-9]{1,2}$", z)))
    sprintf("%02d", as.integer(z))
  }
  anual <- llegir(rutes["anual"])
  canvi <- llegir(rutes["canvi"])
  d5 <- llegir(rutes["d5"])
  anual$any <- as.integer(anual$any)
  anual$Codi_Barri <- codi2(anual$Codi_Barri)
  canvi$Codi_Barri <- codi2(canvi$Codi_Barri)
  d5$Codi_Districte <- codi2(d5$Codi_Districte)
  stopifnot(nrow(anual) == 803L, nrow(canvi) == 73L, nrow(d5) == 10L,
            all(table(anual$any) == 73L), !anyDuplicated(canvi$Codi_Barri),
            !anyDuplicated(d5$Codi_Districte),
            setequal(anual$Codi_Barri, sprintf("%02d", 1:73)))

  # Integritat dels JSON geogràfics verificats en DAT-02.
  reg <- llegir(rutes["reg_geo"])
  for (ruta in c(rutes["geo_b"], rutes["geo_d"])) {
    ref <- reg[reg$ruta_local == ruta, , drop = FALSE]
    stopifnot(nrow(ref) == 1L,
              identical(tolower(ref$md5),
                        tolower(unname(as.character(tools::md5sum(ruta))))))
  }
  convertir_geometria <- function(ruta, camp_codi) {
    z <- jsonlite::fromJSON(ruta, simplifyDataFrame = TRUE)
    stopifnot(camp_codi %in% names(z), "geometria_etrs89" %in% names(z))
    z$Codi <- codi2(z[[camp_codi]])
    g <- sf::st_as_sfc(z$geometria_etrs89, crs = 25831)
    sf::st_sf(Codi = z$Codi, geometry = g)
  }
  geo_b <- convertir_geometria(rutes["geo_b"], "codi_barri")
  geo_d <- convertir_geometria(rutes["geo_d"], "Codi_Districte")
  stopifnot(nrow(geo_b) == 73L, nrow(geo_d) == 10L,
            !anyDuplicated(geo_b$Codi), !anyDuplicated(geo_d$Codi),
            all(sf::st_is_valid(geo_b)), all(sf::st_is_valid(geo_d)))

  # Paleta accessible de treball: colors foscos amb contrast >= 4,5:1
  # sobre blanc per als principals elements gràfics (això NO és una
  # certificació WCAG del PDF ni substitueix text, llegendes i formes).
  # L'estil de la plantilla UOC es conserva al document LaTeX.
  pal <- list(
    navy = "#1F355E", blue = "#0072B2", teal = "#008264",
    orange = "#B85200", purple = "#874D9D",
    cream = "#F7F7F7", ink = "#263341",
    grey = "#C3CBD3", grey_dark = "#4D5863",
    grid = "#E9EDF1"
  )
  # Control de contrast dels traços, símbols i textos sobre fons blanc.
  contrast_blanc <- function(hexa) {
    rgb <- as.numeric(grDevices::col2rgb(hexa)) / 255
    rgb <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    luminancia <- sum(rgb * c(0.2126, 0.7152, 0.0722))
    1.05 / (luminancia + 0.05)
  }
  stopifnot(all(vapply(pal[c("navy", "blue", "teal", "orange", "ink")],
                       contrast_blanc, numeric(1)) >= 4.5))
  tema <- function(mida = 11) {
    ggplot2::theme_minimal(base_family = "sans", base_size = mida) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", colour = pal$navy,
                                  size = ggplot2::rel(1.05), margin = ggplot2::margin(b = 6)),
        plot.subtitle = ggplot2::element_text(colour = pal$ink, size = ggplot2::rel(.92)),
        axis.title = ggplot2::element_text(colour = pal$ink, size = ggplot2::rel(.95)),
        axis.text = ggplot2::element_text(colour = pal$ink, size = ggplot2::rel(.89)),
        panel.grid.minor = ggplot2::element_blank(),
        panel.grid.major = ggplot2::element_line(colour = pal$grid, linewidth = .27),
        legend.title = ggplot2::element_text(colour = pal$ink, face = "bold", size = ggplot2::rel(.90)),
        legend.text = ggplot2::element_text(colour = pal$ink, size = ggplot2::rel(.83)),
        legend.position = "bottom", plot.background = ggplot2::element_rect(fill = "white", colour = NA),
        panel.background = ggplot2::element_rect(fill = "white", colour = NA),
        plot.margin = ggplot2::margin(8, 12, 9, 12))
  }
  tema_mapa <- function() {
    ggplot2::theme_void(base_family = "sans", base_size = 12) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(colour = pal$navy, face = "bold", size = 14,
                                  margin = ggplot2::margin(b = 9)),
        strip.text = ggplot2::element_text(colour = pal$navy, face = "bold", size = 13),
        legend.position = "right", legend.direction = "vertical",
        legend.title = ggplot2::element_text(colour = pal$ink, face = "bold", size = 10.5),
        legend.text = ggplot2::element_text(colour = pal$ink, size = 9),
        legend.key.height = grid::unit(7, "mm"),
        plot.margin = ggplot2::margin(9, 9, 8, 9),
        plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  }
  nombre <- function(x) format(round(x, 2), trim = TRUE, decimal.mark = ",", nsmall = 0)
  etiquetes <- function(x) vapply(x, nombre, character(1))
  escala_seq <- function(lim, unitat) {
    # Escala perceptual de lluminositat progressiva, apta per a moltes
    # formes de daltonisme. 'E' = cividis (viridisLite).
    # begin/end eviten els extrems massa foscos o massa pàl·lids.
    ggplot2::scale_fill_viridis_c(
      option = "E", begin = 0.06, end = 0.90,
      limits = lim, labels = etiquetes, na.value = pal$grey,
      name = unitat,
      guide = ggplot2::guide_colourbar(barheight = grid::unit(43, "mm"), order = if (identical(unitat, "Població 16+ (%)")) 1L else 0L))
  }
  escala_div <- function(x, unitat) {
    # Punt neutre exactament a zero; extrems simètrics, sense retallar
    # cap dada ni canviar la classificació/els rangs originals.
    m <- max(abs(x[is.finite(x)]))
    stopifnot(is.finite(m) && m > 0)
    ggplot2::scale_fill_gradient2(
      low = "#2166AC", mid = pal$cream, high = "#B35806",
      midpoint = 0, limits = c(-m, m), labels = etiquetes,
      na.value = pal$grey, name = unitat,
      guide = ggplot2::guide_colourbar(barheight = grid::unit(43, "mm")))
  }
  # Sense dada: contorn discontinu per distingir-lo també sense color.
  destacar_absencies <- function(p, z) {
    absents <- z[is.na(z$valor), , drop = FALSE]
    if (nrow(absents) == 0L) return(p)
    p + ggplot2::geom_sf(
      data = absents, ggplot2::aes(linetype = "Sense dada"),
      colour = pal$grey_dark, fill = NA, linewidth = 0.35,
      inherit.aes = FALSE, show.legend = TRUE
    ) +
      ggplot2::scale_linetype_manual(
        values = c("Sense dada" = "22"), name = NULL,
        guide = ggplot2::guide_legend(
          override.aes = list(colour = pal$grey_dark, linewidth = 1.1)))
  }
  directori <- "resultats/figures/VIS-01"
  dir.create(directori, recursive = TRUE, showWarnings = FALSE)
  # Només se sobreescriuen els PNG de sortida de VIS-01: no els originals.
  desar <- function(p, nom, ample = 9, alt = 6.3) {
    dest <- file.path(directori, nom)
    dispositiu <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
    ggplot2::ggsave(dest, plot = p, width = ample, height = alt,
                    dpi = 260, bg = "white", device = dispositiu, limitsize = TRUE)
    stopifnot(file.exists(dest), file.info(dest)$size > 5000)
    invisible(dest)
  }
  valors_barri <- function(columna, any_ref = NULL) {
    if (is.null(any_ref)) {
      stopifnot(columna %in% names(canvi))
      z <- canvi[, c("Codi_Barri", columna), drop = FALSE]
    } else {
      stopifnot(columna %in% names(anual), any_ref %in% c(2015L, 2025L))
      z <- anual[anual$any == any_ref, c("Codi_Barri", columna), drop = FALSE]
    }
    stopifnot(nrow(z) == 73L, !anyDuplicated(z$Codi_Barri))
    z <- z[match(geo_b$Codi, z$Codi_Barri), , drop = FALSE]
    stopifnot(!anyNA(z$Codi_Barri))
    z[[columna]]
  }
  mapa_senzill <- function(geo, x, unitat, seq = FALSE, lim = NULL,
                          any_etiqueta = NULL) {
    stopifnot(length(x) == nrow(geo), all(is.finite(x) | is.na(x)))
    z <- geo
    z$valor <- x
    p <- ggplot2::ggplot(z) +
      ggplot2::geom_sf(ggplot2::aes(fill = valor), colour = "#EDF0F3", linewidth = .17) +
      ggplot2::coord_sf(datum = NA, expand = FALSE) + tema_mapa() +
      ggplot2::labs(title = any_etiqueta)
    if (seq) {
      if (is.null(lim)) lim <- range(x, na.rm = TRUE)
      p <- p + escala_seq(lim, unitat)
    } else p <- p + escala_div(x, unitat)
    destacar_absencies(p, z)
  }
  # MAPES DE CANVI (escales i universos validats en ANA-02.1).
  canvis <- list(
    list(nom = "ANA-02_01_canvi_D1_25_39_2015_2025.png",
         col = "D1_25_39_pct_delta_pp", unitat = "Canvi (p. p.)", n = 73L, seq = FALSE),
    list(nom = "ANA-02_01_canvi_D2_educacio_2015_2025.png",
         col = "D2_cat5_16plus_pct_delta_pp", unitat = "Canvi (p. p.)", n = 68L, seq = TRUE),
    list(nom = "ANA-02_01_canvi_D3_origen_2015_2025.png",
         col = "D3_fora_Espanya_25_39_pct_delta_pp", unitat = "Canvi (p. p.)", n = 58L, seq = TRUE),
    list(nom = "ANA-02_01_canvi_D4_unipersonals_2015_2025.png",
         col = "D4_unipersonals_adults_per_1000_habitants_delta_per_1000",
         unitat = "Canvi per 1.000 hab.", n = 73L, seq = FALSE),
    list(nom = "ANA-02_01_canvi_D6_lloguer_real_2015_2025.png",
         col = "lloguer_m2_real_2025_F011_variacio_real_pct", unitat = "Canvi real (%)", n = 73L, seq = FALSE),
    list(nom = "ANA-02_01_canvi_D6_usat_real_2015_2025.png",
         col = "preu_m2_usat_real_2025_F012_variacio_real_pct", unitat = "Canvi real (%)", n = 68L, seq = FALSE)
  )
  registre <- list()
  registrar <- function(nom, tipus, n, detall) {
    registre[[length(registre) + 1L]] <<- data.frame(
      figura = nom, tipus = tipus, n_unitats = n, criteri = detall,
      stringsAsFactors = FALSE)
  }
  for (c in canvis) {
    x <- valors_barri(c$col)
    if (sum(is.finite(x)) != c$n) stop("Cobertura inesperada: ", c$nom)
    if (c$seq && min(x, na.rm = TRUE) < 0)
      stop("Paleta seqüencial no apta per a canvis negatius: ", c$nom)
    p <- mapa_senzill(geo_b, x, c$unitat, seq = c$seq)
    desar(p, c$nom)
    registrar(c$nom, "Canvi barri", c$n, "Canvis 2015–2025; gris = no disponible")
  }
  col_d5 <- "saldo_interdistrital_per_1000_habitants_delta"
  stopifnot(col_d5 %in% names(d5))
  d5_ord <- d5[match(geo_d$Codi, d5$Codi_Districte), , drop = FALSE]
  stopifnot(!anyNA(d5_ord$Codi_Districte))
  desar(mapa_senzill(geo_d, d5_ord[[col_d5]], "Canvi taxa / 1.000 hab."),
        "ANA-02_01_canvi_D5_districtes_2015_2025.png")
  registrar("ANA-02_01_canvi_D5_districtes_2015_2025.png", "Canvi districte", 10L,
           "Canvi de taxa de saldo; no és el saldo 2025")

  # MAPES DE NIVELL 2015/2025: LÍMITS FIXOS PER A CADA PARELLA.
  nivells <- list(
    list(prefix = "D2_educacio", camp = "D2_cat5_16plus_pct",
         unitat = "Població 16+ (%)", n15 = 68L, n25 = 72L),
    list(prefix = "D6_lloguer_real", camp = "lloguer_m2_real_2025_F011",
         unitat = "€/m²/mes (2025)", n15 = 73L, n25 = 73L)
  )
  for (c in nivells) {
    x15 <- valors_barri(c$camp, 2015L)
    x25 <- valors_barri(c$camp, 2025L)
    stopifnot(sum(is.finite(x15)) == c$n15,
              sum(is.finite(x25)) == c$n25)
    limits <- range(c(x15, x25), na.rm = TRUE)
    for (a in c(2015L, 2025L)) {
      x <- if (a == 2015L) x15 else x25
      nom <- paste0("ANA-02_01_nivell_", c$prefix, "_", a, ".png")
      desar(mapa_senzill(geo_b, x, c$unitat, seq = TRUE,
                         lim = limits, any_etiqueta = as.character(a)), nom)
      registrar(nom, "Nivell barri", sum(is.finite(x)),
               "Escala compartida pels dos anys; gris = no disponible")
    }
    # Versió comparativa A + B, en una sola figura, sense dobles llegendes.
    parell <- rbind(
      data.frame(Codi = geo_b$Codi, any = "2015", valor = x15),
      data.frame(Codi = geo_b$Codi, any = "2025", valor = x25)
    )
    z <- geo_b[match(parell$Codi, geo_b$Codi), , drop = FALSE]
    z$any <- factor(parell$any, levels = c("2015", "2025"))
    z$valor <- parell$valor
    p <- ggplot2::ggplot(z) +
      ggplot2::geom_sf(ggplot2::aes(fill = valor), colour = "#EDF0F3", linewidth = .13) +
      ggplot2::facet_wrap(~ any, nrow = 1L) +
      ggplot2::coord_sf(datum = NA, expand = FALSE) +
      escala_seq(limits, c$unitat) + tema_mapa()
    p <- destacar_absencies(p, z)
    nom <- paste0("comparacio_nivells_", c$prefix, "_2015_2025.png")
    desar(p, nom, ample = 12, alt = 6.2)
    registrar(nom, "Nivells comparats", 146L,
             "Una escala cromàtica per als dos anys; 73 barris cadascun")
  }

  # GRÀFICS ESTADÍSTICS, sempre amb noms llegibles i dades originals.
  b2015 <- anual[anual$any == 2015L, , drop = FALSE]
  b2015 <- b2015[match(canvi$Codi_Barri, b2015$Codi_Barri), , drop = FALSE]
  stopifnot(!anyNA(b2015$Codi_Barri),
            identical(b2015$Codi_Barri, canvi$Codi_Barri))
  rho <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    stopifnot(sum(ok) >= 3L)
    unname(stats::cor(x[ok], y[ok], method = "spearman"))
  }
  dispersio <- function(x, y, nom, xlab, ylab, n_esperat, rho_esperat = NULL) {
    ok <- is.finite(x) & is.finite(y)
    stopifnot(sum(ok) == n_esperat)
    r <- rho(x, y)
    if (!is.null(rho_esperat) && abs(r - rho_esperat) > .003)
      stop("Recompte/correlació no reproduïble: ", nom)
    z <- data.frame(x = x[ok], y = y[ok])
    p <- ggplot2::ggplot(z, ggplot2::aes(x = x, y = y)) +
      ggplot2::geom_hline(yintercept = 0, colour = "#ABBAC5", linewidth = .35) +
      ggplot2::geom_point(shape = 21L, size = 2.6, stroke = .48,
                          colour = pal$navy, fill = pal$blue, alpha = .90) +
      ggplot2::labs(x = xlab, y = ylab,
                    subtitle = sprintf("%s barris · ρ de Spearman = %s",
                                       sum(ok), nombre(r))) +
      tema(12)
    desar(p, nom, ample = 8.6, alt = 5.3)
    registrar(nom, "Dispersió", sum(ok), "Correlació descriptiva, no causal")
  }
  dispersio(
    canvi$D2_cat5_16plus_pct_delta_pp,
    canvi$lloguer_m2_real_2025_F011_variacio_real_pct,
    "ANA-01_02_D2_vs_lloguer_real.png",
    "Canvi educatiu (p. p.)", "Variació real del lloguer (%)",
    n_esperat = 68L, rho_esperat = .178875)
  dispersio(
    b2015$D2_cat5_16plus_pct,
    canvi$lloguer_m2_real_2025_F011_variacio_real_pct,
    "ANA-04_01_educacio_inicial_vs_variacio_lloguer.png",
    "Nivell educatiu inicial, 2015 (%)", "Variació real del lloguer (%)",
    n_esperat = 68L, rho_esperat = -.37474)
  dispersio(
    b2015$lloguer_m2_real_2025_F011,
    canvi$lloguer_m2_real_2025_F011_variacio_real_pct,
    "ANA-04_01_lloguer_inicial_vs_variacio_real.png",
    "Lloguer inicial, 2015 (€/m²/mes, euros 2025)",
    "Variació real del lloguer (%)", n_esperat = 73L,
    rho_esperat = -.418456)

  panell <- llegir(rutes["panell_d2"])
  stopifnot(nrow(panell) == 11L,
            all(c("any", "mediana_mostra_variable", "mediana_panell_fix") %in% names(panell)),
            setequal(panell$any, 2015:2025))
  p_d2 <- data.frame(
    any = rep(panell$any, 2L),
    mediana = c(panell$mediana_mostra_variable, panell$mediana_panell_fix),
    serie = factor(rep(c("Barris disponibles", "Panell fix (62 barris)"),
                       each = nrow(panell)),
                   levels = c("Barris disponibles", "Panell fix (62 barris)")))
  p <- ggplot2::ggplot(p_d2, ggplot2::aes(x = any, y = mediana,
                                colour = serie, linetype = serie, shape = serie)) +
    ggplot2::geom_line(linewidth = .95) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::scale_colour_manual(values = c(pal$navy, pal$orange)) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed")) +
    ggplot2::scale_shape_manual(values = c(16L, 17L)) +
    ggplot2::scale_x_continuous(breaks = 2015:2025) +
    ggplot2::labs(x = "Any", y = "Mediana del nivell educatiu (%)",
                  colour = NULL, linetype = NULL, shape = NULL) + tema(12)
  desar(p, "ANA-01_02_D2_panell_fix_variable.png", ample = 9, alt = 5.5)
  registrar("ANA-01_02_D2_panell_fix_variable.png", "Sèrie temporal", 11L,
           "Comparació de mostra variable i panell fix")

  br <- llegir(rutes["bretxes"])
  camps_br <- c("any", "indicador", "mediana_bretxa_dona_menys_home_pp")
  stopifnot(all(camps_br %in% names(br)), nrow(br) == 33L,
            setequal(br$any, 2015:2025))
  etiquetes_br <- c(D1_25_39 = "Adults de 25–39 anys",
                    D2_educacio = "Estudis categoria 5",
                    D3_origen = "Nascuts fora d’Espanya (25–39)")
  stopifnot(setequal(br$indicador, names(etiquetes_br)))
  br$serie <- factor(unname(etiquetes_br[br$indicador]),
                     levels = unname(etiquetes_br))
  p <- ggplot2::ggplot(br, ggplot2::aes(x = any,
       y = mediana_bretxa_dona_menys_home_pp,
       colour = serie, linetype = serie, shape = serie)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#A4B3BE", linewidth = .45) +
    ggplot2::geom_line(linewidth = .98) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::scale_colour_manual(values = c(pal$navy, pal$orange, pal$teal)) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash")) +
    ggplot2::scale_shape_manual(values = c(16L, 17L, 15L)) +
    ggplot2::scale_x_continuous(breaks = 2015:2025) +
    ggplot2::labs(x = "Any", y = "Bretxa dones − homes (p. p.)",
                  colour = NULL, linetype = NULL, shape = NULL) + tema(11)
  desar(p, "ANA-08_01_bretxes_sexe_D1_D2_D3.png", ample = 9, alt = 5.7)
  registrar("ANA-08_01_bretxes_sexe_D1_D2_D3.png", "Sèrie temporal", 33L,
           "Medianes anuals sobre barris disponibles; eix de sexe registral")

  mov <- llegir(rutes["mobilitat"])
  stopifnot(all(c("any", "SEXE", "canvis_entre_districtes",
                  "canvis_dins_districtes") %in% names(mov)))
  mov <- mov[as.character(mov$SEXE) == "total", , drop = FALSE]
  stopifnot(nrow(mov) == 11L, setequal(mov$any, 2015:2025))
  movl <- rbind(
    data.frame(any = mov$any, n = mov$canvis_entre_districtes,
               serie = "Entre districtes"),
    data.frame(any = mov$any, n = mov$canvis_dins_districtes,
               serie = "Dins del districte")
  )
  p <- ggplot2::ggplot(movl, ggplot2::aes(x = any, y = n,
                                  colour = serie, linetype = serie,
                                  shape = serie)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::scale_colour_manual(values = c("Dins del districte" = pal$orange,
                                            "Entre districtes" = pal$navy)) +
    ggplot2::scale_linetype_manual(values = c("Dins del districte" = "dashed",
                                              "Entre districtes" = "solid")) +
    ggplot2::scale_shape_manual(values = c("Dins del districte" = 15L,
                                           "Entre districtes" = 16L)) +
    ggplot2::scale_x_continuous(breaks = 2015:2025) +
    ggplot2::scale_y_continuous(labels = function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE)) +
    ggplot2::labs(x = "Any", y = "Canvis de domicili registrats",
                  colour = NULL, linetype = NULL, shape = NULL) + tema(12)
  desar(p, "mobilitat_ciutat_2015_2025.png", ample = 9, alt = 5.5)
  registrar("mobilitat_ciutat_2015_2025.png", "Sèrie temporal", 11L,
           "No es compten entrades i sortides interdistrictals dues vegades")

  sub <- llegir(rutes["subperiodes"])
  stopifnot(all(c("inici", "final", "indicador", "mediana_canvi") %in% names(sub)))
  sub <- sub[sub$indicador %in% c("D6_lloguer_real", "D6_usat_real"), , drop = FALSE]
  stopifnot(nrow(sub) == 6L)
  sub$periode <- factor(paste0(sub$inici, "–", sub$final),
                        levels = c("2015–2019", "2019–2022", "2022–2025"))
  sub$serie <- factor(ifelse(sub$indicador == "D6_lloguer_real",
                             "Lloguer", "Compravenda d’usat"),
                      levels = c("Lloguer", "Compravenda d’usat"))
  p <- ggplot2::ggplot(sub, ggplot2::aes(x = periode, y = mediana_canvi,
                               fill = serie)) +
    ggplot2::geom_hline(yintercept = 0, colour = pal$ink, linewidth = .45) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = .76), width = .65) +
    ggplot2::scale_fill_manual(values = c("Lloguer" = pal$navy,
                                          "Compravenda d’usat" = pal$orange)) +
    ggplot2::labs(x = "Subperíode", y = "Mediana de la variació real (%)",
                  fill = NULL) + tema(12)
  desar(p, "subperiodes_habitatge_real.png", ample = 8.8, alt = 5.3)
  registrar("subperiodes_habitatge_real.png", "Subperíodes", 6L,
           "Trams de 4, 3 i 3 anys; variacions acumulades, no anualitzades")

  # Auditoria dels dos punts extrems, sense canviar-ne el valor ni treure'ls.
  ind <- canvi$lloguer_m2_real_2025_F011_variacio_real_pct
  valids <- is.finite(ind) & ind > 100
  extrems <- canvi[valids, c("Codi_Barri"), drop = FALSE]
  if (nrow(extrems)) {
    z25 <- anual[anual$any == 2025L, , drop = FALSE]
    extrems$Nom_Barri <- z25$Nom_Barri[match(extrems$Codi_Barri, z25$Codi_Barri)]
    extrems$variacio_real_lloguer_pct <- ind[valids]
  } else {
    extrems <- data.frame(Codi_Barri = character(), Nom_Barri = character(),
                           variacio_real_lloguer_pct = numeric())
  }
  utils::write.csv(extrems, file.path(directori, "auditoria_extrems_lloguer.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  registre <- do.call(rbind, registre)
  utils::write.csv(registre, file.path(directori, "registre_figures_VIS-01.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(nrow(registre) == 20L,
            !anyDuplicated(registre$figura),
            all(file.exists(file.path(directori, registre$figura))))

  # SINCRONITZACIÓ OPCIONAL AMB EL PROJECTE TeXworks (DIRECTORI EXTERN).
  # IMPORTANT: NO crear "figures/" dins del projecte d'R.
  # Només se sincronitzen les figures enumerades a registre_figures_VIS-01.csv.
  # Altres imatges del LaTeX (Gantt, ODS, cartografia general...) no es toquen.
  tipus_mapa <- c("Canvi barri", "Canvi districte",
                  "Nivell barri", "Nivells comparats")
  stopifnot(all(registre$tipus %in%
                  c(tipus_mapa, "Dispersió", "Sèrie temporal", "Subperíodes")))
  carpeta_relativa <- ifelse(registre$tipus %in% tipus_mapa,
                            "figures/mapes", "figures/grafics")
  origen_figures <- file.path(directori, registre$figura)
  stopifnot(all(file.exists(origen_figures)))

  cat("VIS-01.1 - FIGURES ACCESSIBLES REGENERADES\n")
  cat("Figures PNG generades: ", nrow(registre), "\n", sep = "")
  cat("Resultats dins del projecte R: ",
      normalizePath(directori, winslash = "/", mustWork = TRUE), "\n", sep = "")
  if (isTRUE(sincronitzar_amb_latex)) {
    if (!dir.exists(directori_latex)) {
      stop("Les 20 figures s'han generat al projecte R, pero NO s'han copiat: ",
           "la carpeta TeXworks no existeix o no es accessible: ",
           directori_latex, "\n",
           "Comprova la ruta 'directori_latex' a l'inici de l'script.")
    }
    # Exigir un projecte LaTeX real: no crear una estructura dins d'una ruta equivocada.
    fitxers_tex <- list.files(directori_latex, pattern = "[.]tex$",
                             recursive = FALSE, full.names = TRUE)
    if (!length(fitxers_tex)) {
      stop("Les figures s'han generat, pero no s'han sincronitzat. ",
           "No s'ha trobat cap .tex a la carpeta indicada: ", directori_latex)
    }
    destins_tex <- file.path(directori_latex, carpeta_relativa, registre$figura)
    for (subcarpeta in unique(carpeta_relativa)) {
      dir.create(file.path(directori_latex, subcarpeta),
                 recursive = TRUE, showWarnings = FALSE)
    }
    for (i in seq_along(origen_figures)) {
      if (!isTRUE(file.copy(origen_figures[i], destins_tex[i],
                            overwrite = TRUE, copy.date = TRUE))) {
        stop("No s'ha pogut copiar al projecte LaTeX: ", destins_tex[i])
      }
    }
    stopifnot(all(file.exists(destins_tex)),
              identical(unname(tools::md5sum(origen_figures)),
                        unname(tools::md5sum(destins_tex))))
    cat("Sincronitzacio amb el projecte LaTeX: CORRECTA\n")
    cat("Carpeta LaTeX: ",
        normalizePath(directori_latex, winslash = "/", mustWork = TRUE),
        "\n", sep = "")
    cat("Figures copiades: ",
        sum(carpeta_relativa == "figures/mapes"), " a figures/mapes/ i ",
        sum(carpeta_relativa == "figures/grafics"), " a figures/grafics/\n",
        sep = "")
    cat("Integritat de les copies: MD5 verificat.\n")
  } else {
    cat("Sincronitzacio amb LaTeX: desactivada.\n",
        "Copia manualment les figures de VIS-01 a la carpeta de TeXworks.\n",
        sep = "")
  }
  cat("Recompila el document .tex de TeXworks per actualitzar el PDF.\n")
  cat("Límits cromàtics de 2015/2025: compartits per indicador.\n")
  cat("Nivells i canvis positius: cividis. Canvis amb signe: blau-neutre-taronja.\n")
  cat("Absències en gris i amb contorn discontinu; traços i símbols diferenciats.\n")
  cat("Dades de CSV validades, sense imputacions ni modificació de valors.\n")
  cat("Originals i resultats ANA-01/02/04/08 intactes.\n")
})

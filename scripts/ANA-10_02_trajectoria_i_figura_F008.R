# ============================================================
# ANA-10.2 - Trajectòria anual del subconjunt educatiu F008
# Projecte: TFM Barcelona 2015-2025
# Reutilitza ANA-10.1; no fa cap inferència sobre la composició
# de tots els canvis de domicili. Sense imputació.
# Genera CSV i figura de la categoria universitaris/CFGS
# en moviments ENTRE districtes sobre tres categories completes.
# Executar des de l'arrel del projecte, sessió neta.
# ============================================================

local({
  entrada <- "resultats/taules/ANA-10_01_F008_categories_anuals.csv"
  stopifnot(file.exists(entrada))
  d <- utils::read.csv(entrada, fileEncoding = "UTF-8-BOM",
                       stringsAsFactors = FALSE)
  camps <- c("any", "tipus_moviment", "categoria", "nombre",
             "total_tres_categories", "pct_sobre_tres_categories")
  stopifnot(all(camps %in% names(d)), nrow(d) == 66L)
  f <- d[d$tipus_moviment == "Entre districtes", , drop = FALSE]
  anys <- 2015:2025
  stopifnot(nrow(f) == 33L, identical(sort(unique(f$any)), anys),
            all(table(f$any) == 3L))
  ag <- lapply(anys, function(y) {
    s <- f[f$any == y, , drop = FALSE]
    stopifnot(nrow(s) == 3L, length(unique(s$categoria)) == 3L,
              length(unique(s$total_tres_categories)) == 1L,
              sum(s$nombre) == s$total_tres_categories[1L])
    u <- s[grepl("^Estudis universitaris", s$categoria), , drop = FALSE]
    stopifnot(nrow(u) == 1L, u$nombre >= 0)
    p <- 100 * u$nombre / s$total_tres_categories[1L]
    stopifnot(isTRUE(all.equal(p, u$pct_sobre_tres_categories,
                               tolerance = 1e-10)))
    data.frame(any = y, universitaris_Cfgs_entre_districtes = u$nombre,
               tres_categories_entre_districtes = s$total_tres_categories[1L],
               pct_seleccionat = p)
  })
  res <- do.call(rbind, ag)
  rownames(res) <- NULL
  stopifnot(nrow(res) == 11L)

  segur <- function(ruta, crear) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile("ANA10_02_", tmpdir = dirname(ruta),
                    fileext = paste0(".", tools::file_ext(ruta)))
    on.exit(unlink(tmp), add = TRUE)
    crear(tmp)
    stopifnot(file.exists(tmp), file.info(tmp)$size > 0)
    if (file.exists(ruta)) {
      m <- unname(as.character(tools::md5sum(c(ruta, tmp))))
      if (!identical(m[1L], m[2L]))
        stop("Fitxer preexistent diferent, no es reescriu: ", ruta)
    } else if (!file.rename(tmp, ruta)) stop("No es pot escriure: ", ruta)
  }
  t <- "resultats/taules/ANA-10_02_trajectoria_interdistrictal_F008.csv"
  segur(t, function(tmp) utils::write.csv(res, tmp, row.names = FALSE,
                                          fileEncoding = "UTF-8"))
  # Estil identic al VIS-01: ggplot2 theme_minimal, paleta blau mari,
  # quadrícula clara i sense titol intern (peu i font al document LaTeX).
  # La substitucio del PNG anterior ES explicita i en conserva una copia.
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Cal ggplot2, ja previst a VIS-01, per reproduir la figura.")
  navy <- "#1F355E"
  ink <- "#263341"
  grid <- "#E9EDF1"
  extrems <- res[res$any %in% c(2015L, 2025L), , drop = FALSE]
  extrems$etiqueta <- paste0(format(round(extrems$pct_seleccionat, 2),
                                   decimal.mark = ",", nsmall = 2), "%")
  p <- ggplot2::ggplot(res, ggplot2::aes(x = any, y = pct_seleccionat)) +
    ggplot2::geom_line(colour = navy, linewidth = 0.85) +
    ggplot2::geom_point(colour = navy, size = 2.3, shape = 16) +
    ggplot2::geom_text(data = extrems,
                       ggplot2::aes(label = etiqueta),
                       colour = navy, hjust = c(-0.05, 1.10),
                       vjust = -0.65, size = 3.25,
                       inherit.aes = TRUE) +
    ggplot2::scale_x_continuous(breaks = anys,
                                limits = c(2014.6, 2025.4), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = seq(46, 54, 2),
                                limits = c(45, 55), expand = c(0, 0)) +
    ggplot2::labs(x = "Any",
                  y = "Universitaris i CFGS dins les tres categories (%)") +
    ggplot2::theme_minimal(base_family = "sans", base_size = 11) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(colour = ink, size = ggplot2::rel(0.95)),
      axis.text = ggplot2::element_text(colour = ink, size = ggplot2::rel(0.89)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = grid, linewidth = .27),
      legend.position = "none",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(8, 12, 9, 12))

  g <- "resultats/figures/VIS-01/ANA-10_02_perfil_educatiu_interdistrictal.png"
  dir.create(dirname(g), recursive = TRUE, showWarnings = FALSE)
  temporal <- tempfile("ANA10_estil_", tmpdir = dirname(g), fileext = ".png")
  on.exit(unlink(temporal), add = TRUE)
  dispositiu <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
  ggplot2::ggsave(temporal, plot = p, width = 9, height = 5.5,
                  dpi = 260, bg = "white", device = dispositiu)
  stopifnot(file.exists(temporal), file.info(temporal)$size > 5000)
  actualitzar_figura <- TRUE # canvi deliberat, NOMES per a aquest PNG
  if (file.exists(g)) {
    suma <- unname(as.character(tools::md5sum(c(g, temporal))))
    if (!identical(suma[1], suma[2])) {
      if (!actualitzar_figura) stop("La figura existeix i es diferent: ", g)
      copia <- sub("\\.png$", "_estil_anterior.png", g)
      if (!file.exists(copia) && !file.copy(g, copia))
        stop("No es pot guardar una copia de la figura anterior: ", copia)
      if (!file.copy(temporal, g, overwrite = TRUE))
        stop("No es pot actualitzar la figura: ", g)
    }
  } else if (!file.copy(temporal, g)) stop("No es pot crear la figura: ", g)
  cat("ANA-10.2 | 11 anys de composició condicionada verificats.\n")
  print(res[, c("any", "pct_seleccionat")], row.names = FALSE)
  cat("Sortides: ", t, " / ", g, "\n")
})

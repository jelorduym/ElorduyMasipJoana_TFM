# ==========================================
# DAT-02.5 - Validació cartogràfica dels AEB
# Font: Open Data BCN
# Període d'estudi: 2015-2025
# ==========================================

library(jsonlite)
library(sf)

# ==========================================
# 1. Fonts i descàrregues
# ==========================================

api <- paste0(
  "https://opendata-ajuntament.barcelona.cat/",
  "data/api/3/action/package_show?id=20170706-districtes-barris"
)
resposta <- jsonlite::fromJSON(api)
stopifnot(isTRUE(resposta$success))
recursos <- resposta$result$resources

carpeta <- "dades/originals/cartografia_AEB"
carpeta_ref <- file.path(carpeta, "referencies")
dir.create(carpeta_ref, recursive = TRUE, showWarnings = FALSE)

noms_fonts <- c(
  "BarcelonaCiutat_AreesEstadistiquesBasiques.csv",
  "2014_Unitats_Administratives_BCN.shp",
  "Unitats_Administratives_BCN.geojson"
)
index_fonts <- match(noms_fonts, recursos$name)
stopifnot(!anyNA(index_fonts), !anyDuplicated(index_fonts))
fonts <- recursos[index_fonts, , drop = FALSE]

rutes_fonts <- c(
  file.path(carpeta, noms_fonts[1]),
  file.path(carpeta_ref, paste0(noms_fonts[2:3], ".download"))
)

descarregar <- function(url, desti) {
  if (!file.exists(desti)) {
    temporal <- tempfile(tmpdir = dirname(desti), fileext = ".part")
    on.exit(unlink(temporal), add = TRUE)
    download.file(url, temporal, mode = "wb", quiet = TRUE)
    if (!file.exists(temporal) || file.info(temporal)$size <= 0) {
      stop("Descàrrega buida: ", basename(desti))
    }
    if (!file.rename(temporal, desti)) {
      stop("No s'ha pogut desar: ", desti)
    }
  }
  stopifnot(file.exists(desti), file.info(desti)$size > 0)
  invisible(desti)
}

for (i in seq_along(rutes_fonts)) {
  descarregar(fonts$url[i], rutes_fonts[i])
}

# Els recursos SHP i GeoJSON es distribueixen en fitxers ZIP.
stopifnot(
  all(vapply(rutes_fonts[2:3], function(fitxer) {
    bytes <- as.integer(readBin(fitxer, "raw", n = 2))
    identical(bytes, c(80L, 75L))
  }, logical(1)))
)

# ==========================================
# 2. Codis territorials i geometries del CSV
# ==========================================

obtenir_claus <- function(dades, columnes) {
  stopifnot(all(columnes %in% names(dades)))
  codis <- lapply(dades[columnes], function(x) {
    x <- trimws(as.character(x))
    stopifnot(!anyNA(x), all(grepl("^[0-9]+$", x)))
    as.character(as.integer(x))
  })
  do.call(paste, c(codis, sep = "|"))
}

aeb_geo <- read.csv(
  rutes_fonts[1], colClasses = "character",
  fileEncoding = "UTF-8-BOM", na.strings = character(),
  check.names = FALSE
)
stopifnot(all(c(
  "codi_districte", "codi_barri", "aeb",
  "geometria_etrs89", "geometria_wgs84"
) %in% names(aeb_geo)))

claus_geo <- obtenir_claus(
  aeb_geo, c("codi_districte", "codi_barri", "aeb")
)
stopifnot(length(claus_geo) == 233L, !anyDuplicated(claus_geo))

geom_etrs89 <- sf::st_as_sfc(aeb_geo$geometria_etrs89, crs = 25831)
geom_wgs84 <- sf::st_as_sfc(aeb_geo$geometria_wgs84, crs = 4326)
geom_wgs84_utm <- sf::st_transform(geom_wgs84, 25831)

stopifnot(
  all(sf::st_is_valid(geom_etrs89)),
  all(sf::st_is_valid(geom_wgs84)),
  !any(sf::st_is_empty(geom_etrs89)),
  !any(sf::st_is_empty(geom_wgs84))
)

max_diferencia_crs <- max(abs(
  as.numeric(sf::st_area(geom_etrs89)) -
    as.numeric(sf::st_area(geom_wgs84_utm))
))

# Correspondència amb F001 en tots els anys disponibles del període.
comparar_territoris <- function(any) {
  fitxer <- file.path(
    "dades/originals/F001", paste0(any, "_pad_mdba_sexe_edat-q.csv")
  )
  stopifnot(file.exists(fitxer))
  dades <- read.csv(
    fitxer, colClasses = "character",
    fileEncoding = "UTF-8-BOM", check.names = FALSE
  )
  claus_dem <- unique(obtenir_claus(
    dades, c("Codi_Districte", "Codi_Barri", "AEB")
  ))
  data.frame(
    any = any,
    aeb_demografics = length(claus_dem),
    coincidencia = setequal(claus_geo, claus_dem)
  )
}
comparacio_geo <- do.call(rbind, lapply(2015:2025, comparar_territoris))
stopifnot(all(comparacio_geo$coincidencia))

# Superfície comptada més d'una vegada en el CSV.
unio_csv <- sf::st_union(geom_etrs89)
solapament_csv <- sum(as.numeric(sf::st_area(geom_etrs89))) -
  as.numeric(sf::st_area(unio_csv))

# ==========================================
# 3. Lectura i validació del JSON recent
# ==========================================

llegir_poligons_json <- function(zip) {
  contingut <- utils::unzip(zip, list = TRUE)$Name
  nom_json <- grep("UNITATS_ADM_POLIGONS\\.json$", contingut, value = TRUE)
  stopifnot(length(nom_json) == 1L)

  temporal <- tempfile(pattern = "cartografia_json_")
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  utils::unzip(zip, files = nom_json, exdir = temporal)
  fitxer <- file.path(temporal, nom_json)
  stopifnot(file.exists(fitxer))
  sf::st_read(fitxer, quiet = TRUE)
}

poligons_ref <- llegir_poligons_json(rutes_fonts[3])
stopifnot(
  nrow(poligons_ref) == 1501L,
  "TIPUS_UA" %in% names(poligons_ref),
  sf::st_crs(poligons_ref)$epsg == 25831
)

json_aeb <- poligons_ref[
  !is.na(poligons_ref$TIPUS_UA) & poligons_ref$TIPUS_UA == "AEB",
  , drop = FALSE
]
stopifnot(nrow(json_aeb) == 233L)

claus_json <- obtenir_claus(
  sf::st_drop_geometry(json_aeb), c("DISTRICTE", "BARRI", "AEB")
)
stopifnot(
  !anyDuplicated(claus_json),
  setequal(claus_geo, claus_json),
  all(sf::st_is_valid(json_aeb)),
  !any(sf::st_is_empty(json_aeb))
)

# Comparació de cada geometria, aparellada pel codi i no per l'ordre.
ordre_json_csv <- match(claus_geo, claus_json)
diferencia_csv_json <- sf::st_sym_difference(
  geom_etrs89,
  sf::st_geometry(json_aeb)[ordre_json_csv],
  by_element = TRUE
)
area_diferencia_csv_json <- sum(as.numeric(
  sf::st_area(diferencia_csv_json)
))

# Comprovació de cobertura respecte del terme municipal del mateix JSON.
municipi_ref <- poligons_ref[
  poligons_ref$CONJ_DESCR == "Terme Municipal", , drop = FALSE
]
stopifnot(nrow(municipi_ref) == 1L, all(sf::st_is_valid(municipi_ref)))

unio_recent <- sf::st_union(sf::st_geometry(json_aeb))
geom_municipi <- sf::st_geometry(municipi_ref)
area_municipi <- as.numeric(sf::st_area(geom_municipi))
area_unio_recent <- as.numeric(sf::st_area(unio_recent))
area_no_coberta <- sum(as.numeric(sf::st_area(
  sf::st_difference(geom_municipi, unio_recent)
)))
area_exterior <- sum(as.numeric(sf::st_area(
  sf::st_difference(unio_recent, geom_municipi)
)))
solapament_recent <- sum(as.numeric(sf::st_area(json_aeb))) -
  area_unio_recent

# ==========================================
# 4. Lectura i comparació de la cartografia 2014
# ==========================================

llegir_aeb_2014 <- function(zip) {
  temporal <- tempfile(pattern = "cartografia_2014_", fileext = ".zip")
  on.exit(unlink(temporal), add = TRUE)
  stopifnot(file.copy(zip, temporal))
  ruta <- paste0(
    "/vsizip/", normalizePath(temporal, winslash = "/", mustWork = TRUE)
  )
  capes <- sf::st_layers(ruta)$name
  capa_aeb <- grep("Estad", capes, value = TRUE, ignore.case = TRUE)
  stopifnot(length(capa_aeb) == 1L)
  sf::st_read(ruta, layer = capa_aeb, quiet = TRUE)
}

aeb_2014 <- llegir_aeb_2014(rutes_fonts[2])
stopifnot(
  nrow(aeb_2014) == 233L,
  sf::st_crs(aeb_2014)$epsg == 25831,
  all(sf::st_is_valid(aeb_2014)),
  !any(sf::st_is_empty(aeb_2014))
)

claus_2014 <- obtenir_claus(
  sf::st_drop_geometry(aeb_2014),
  c("C_Distri", "C_Barri", "C_AEB")
)
stopifnot(!anyDuplicated(claus_2014), setequal(claus_2014, claus_json))

geom_2014 <- sf::st_geometry(aeb_2014)[match(claus_json, claus_2014)]
geom_recent <- sf::st_geometry(json_aeb)
diferencia_historica <- sf::st_sym_difference(
  geom_2014, geom_recent, by_element = TRUE
)

superficie_2014 <- as.numeric(sf::st_area(geom_2014))
superficie_recent <- as.numeric(sf::st_area(geom_recent))
diferencia_m2 <- as.numeric(sf::st_area(diferencia_historica))

comparacio_historica <- data.frame(
  aeb = claus_json,
  superficie_2014_m2 = superficie_2014,
  superficie_recent_m2 = superficie_recent,
  diferencia_m2 = diferencia_m2,
  diferencia_pct = 100 * diferencia_m2 / superficie_2014
)
comparacio_historica <- comparacio_historica[
  order(comparacio_historica$aeb), , drop = FALSE
]

# ==========================================
# 5. Diferències del contorn i del territori comú
# ==========================================

unio_2014 <- sf::st_union(geom_2014)
territori_comu <- sf::st_intersection(unio_2014, unio_recent)
stopifnot(
  length(territori_comu) == 1L,
  all(sf::st_is_valid(territori_comu)),
  !any(sf::st_is_empty(territori_comu))
)

area_contorn <- as.numeric(sf::st_area(
  sf::st_sym_difference(unio_2014, unio_recent)
))
diferencies_internes <- sf::st_intersection(
  diferencia_historica, territori_comu
)
area_interna <- sum(as.numeric(sf::st_area(diferencies_internes)))
area_total <- sum(comparacio_historica$diferencia_m2)
area_fora_comu <- area_total - area_interna

solapament_2014 <- sum(as.numeric(sf::st_area(geom_2014))) -
  as.numeric(sf::st_area(unio_2014))

# ==========================================
# 6. Resultats i procedència
# ==========================================

dir.create("resultats/taules", recursive = TRUE, showWarnings = FALSE)
dir.create("metadades", recursive = TRUE, showWarnings = FALSE)

fitxer_taula <- "resultats/taules/DAT-02_05_comparacio_AEB_2014_recent.csv"
fitxer_notes <- "metadades/notes_cartografia_AEB.md"
fitxer_procedencia <- "metadades/registre_procedencia_cartografia_AEB.csv"

write.csv(
  comparacio_historica, fitxer_taula,
  row.names = FALSE, fileEncoding = "UTF-8"
)

registre_cartografia <- data.frame(
  font = c("AEB_CSV", "AEB_2014", "AEB_JSON"),
  conjunt = resposta$result$title,
  nom_recurs = fonts$name,
  id_recurs = fonts$id,
  url_original = fonts$url,
  format_declarat = fonts$format,
  format_real = c("CSV", "ZIP", "ZIP"),
  ultima_modificacio = fonts$last_modified,
  ruta_local = rutes_fonts,
  mida_bytes = as.numeric(file.info(rutes_fonts)$size),
  md5 = unname(tools::md5sum(rutes_fonts)),
  observacions = c(
    "233 AEB amb geometries WKT ETRS89 i WGS84.",
    "Cartografia identificada com a 2014; ZIP amb diverses capes SHP.",
    "JSON dins un ZIP; vigència oficial pendent de confirmar."
  ),
  stringsAsFactors = FALSE
)
write.csv(
  registre_cartografia, fitxer_procedencia,
  row.names = FALSE, fileEncoding = "UTF-8"
)

notes <- c(
  "# DAT-02.5 - Validació cartogràfica dels AEB",
  "",
  "## Fonts i abast",
  "",
  "- Open Data BCN, conjunt `20170706-districtes-barris`.",
  "- CSV específic dels AEB; SHP identificat com a 2014; JSON recent sense any al nom.",
  "- Les dates internes dels arxius no acrediten la vigència oficial de les geometries.",
  "- Es conserven els originals i les empremtes MD5 al registre de procedència.",
  "",
  "## Validacions",
  "",
  sprintf("- AEB a cada font: %d; identificadors coincidents: sí.", nrow(json_aeb)),
  sprintf("- Coincidència amb F001: %d de %d anys.",
          sum(comparacio_geo$coincidencia), nrow(comparacio_geo)),
  "- Geometries vàlides, sense buits; sistema ETRS89 / UTM 31N (EPSG:25831).",
  sprintf("- Diferència màxima de superfície entre WKT ETRS89 i WGS84 transformat: %.4f m2.",
          max_diferencia_crs),
  sprintf("- Diferència acumulada CSV-JSON recent: %.2f m2.",
          area_diferencia_csv_json),
  sprintf("- Solapament del CSV: %.2f m2; del JSON: %.2f m2; del SHP 2014: %.2f m2.",
          solapament_csv, solapament_recent, solapament_2014),
  sprintf("- Superfície municipal de referència: %.4f km2.", area_municipi / 1e6),
  sprintf("- Municipi no cobert pels AEB recents: %.2f m2; AEB fora del municipi: %.2f m2.",
          area_no_coberta, area_exterior),
  "",
  "## Contrast històric 2014-recent",
  "",
  sprintf("- Diferència simètrica acumulada dels AEB: %.2f m2 (%.4f%% de la superfície sumada de 2014).",
          area_total, 100 * area_total / sum(superficie_2014)),
  sprintf("- Diferència entre les unions dels AEB: %.2f m2.", area_contorn),
  sprintf("- Diferències acumulades dins del territori compartit: %.2f m2.", area_interna),
  sprintf("- Diferències acumulades fora del territori compartit: %.2f m2.", area_fora_comu),
  sprintf("- AEB amb diferències relatives superiors al 5%%: %d.",
          sum(comparacio_historica$diferencia_pct > 5)),
  "- Les superfícies de diferència acumulada poden comptar dues vegades zones entre AEB.",
  "",
  "## Decisió metodològica provisional",
  "",
  "- Prioritzar el JSON recent com a geometria comuna de representació per a 2015-2025.",
  "- La coincidència dels codis no demostra l'estabilitat històrica dels límits.",
  "- No modificar les geometries ni redistribuir automàticament dades demogràfiques.",
  "- Valorar una anàlisi de sensibilitat territorial sense fixar-ne ara el llindar.",
  "",
  "## Pendent",
  "",
  "- Confirmar documentalment la vigència de les cartografies.",
  "- Definir i justificar l'anàlisi de sensibilitat territorial."
)
writeLines(enc2utf8(notes), fitxer_notes, useBytes = TRUE)

# ==========================================
# 7. Verificació final (sense tornar a executar l'script)
# ==========================================

stopifnot(
  all(file.exists(c(fitxer_taula, fitxer_notes, fitxer_procedencia))),
  nrow(comparacio_historica) == 233L,
  nrow(registre_cartografia) == 3L,
  all(comparacio_geo$coincidencia),
  nrow(read.csv(fitxer_taula)) == 233L
)

cat("\nVALIDACIÓ FINAL DAT-02.5\n")
cat("AEB comparats:", nrow(comparacio_historica), "\n")
cat("Anys F001 compatibles:", sum(comparacio_geo$coincidencia), "de 11\n")
cat("Diferència CSV-JSON (m2):", round(area_diferencia_csv_json, 2), "\n")
cat("Diferència 2014-recent (m2):", round(area_total, 2), "\n")
cat("Diferències dins del territori comú (m2):", round(area_interna, 2), "\n")
cat("Fonts registrades:", nrow(registre_cartografia), "\n")
cat("Fitxers de sortida verificats: 3 de 3\n")
cat("Script completat correctament.\n")

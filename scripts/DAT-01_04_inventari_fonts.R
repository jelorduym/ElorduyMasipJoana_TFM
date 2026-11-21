# ==========================================
# DAT-01.4 - Validació de l'inventari de fonts
# Projecte: TFM de gentrificació de Barcelona
# ==========================================
#
# L'inventari_fonts.csv és el registre principal de les 27 fonts
# identificades a DAT-01.4 i s'actualitza expressament quan
# es valida una font. Aquest script NO modifica el CSV.
#
# La versió inicial de l'script d'alta de fonts es conserva
# a l'historial de Git.

# 1. Llegir l'inventari existent
ruta <- "metadades/inventari_fonts.csv"
stopifnot(file.exists(ruta))

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM",
  na.strings = character(),
  check.names = FALSE
)

# 2. Verificar l'estructura esperada
columnes <- c(
  "id_font", "organisme", "nom_conjunt", "url_origen",
  "dimensions_relacionades", "variables_candidates",
  "cobertura_temporal", "periodicitat", "escala_territorial",
  "desagregacio_sexe", "canvis_metodologics", "llicencia",
  "estat_verificacio", "observacions"
)

stopifnot(
  identical(names(inventari), columnes),
  nrow(inventari) > 0,
  !anyNA(inventari$id_font),
  !anyDuplicated(inventari$id_font),
  all(nzchar(trimws(inventari$id_font))),
  all(nzchar(trimws(inventari$nom_conjunt))),
  all(nzchar(trimws(inventari$url_origen)))
)

# 3. Comprovar les 27 fonts documentades a DAT-01.4
ids_dat01 <- c(
  "F001", "F001-ALT", "F002", "F002-ALT", "F003", "F003-ALT",
  "F004", "F004-ALT", "F005", "F005-ALT", "F006", "F007",
  "F008", "F009", "F010", "F011", "F012", "F013", "F013-ALT",
  "F014", "GEO001", "GEO002", "F015", "F016", "F004-INE",
  "F004-PAIS", "F017"
)

absents <- setdiff(ids_dat01, inventari$id_font)
stopifnot(length(absents) == 0L)

# 4. Identificar registres pendents de revisar
pendent <- grepl(
  "pendent|verificar",
  paste(
    inventari$estat_verificacio,
    inventari$canvis_metodologics
  ),
  ignore.case = TRUE
)

cat("\nVALIDACIÓ DE L'INVENTARI DAT-01.4\n")
cat("Fonts registrades:", nrow(inventari), "\n")
cat("Fonts inicials de DAT-01.4 localitzades:",
    length(ids_dat01) - length(absents), "de", length(ids_dat01), "\n")
cat("Identificadors duplicats:", sum(duplicated(inventari$id_font)), "\n")
cat("Fonts amb advertiments pendents:",
    sum(pendent, na.rm = TRUE), "\n")
if (any(pendent, na.rm = TRUE)) {
  cat("Codis a revisar:",
      paste(inventari$id_font[pendent], collapse = ", "), "\n")
}
cat("Inventari modificat per aquest script: NO\n")

# Les observacions i els estats de verificació s'editen
# al CSV amb revisió explícita, sense reescriure dades històriques.

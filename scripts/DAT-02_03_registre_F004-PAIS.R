# ==========================================
# DAT-02.3 - Registre de procedència de F004-PAIS
# Font: Ajuntament de Barcelona - Portal Barcelona Dades
# Període del TFM: 2015-2025
# ==========================================

# Dos ZIP originals exportats del portal (sense URL directa de ZIP verificada).
# Cada ZIP conté Metadata.txt i Taula estadistica.csv, codificats en Latin-1.
# No es descomprimeixen ni es modifiquen els originals.

carpeta <- "dades/originals/F004-PAIS"
sortida <- "metadades/registre_procedencia_F004-PAIS.csv"

taules <- data.frame(
  taula = c("pais_naixement", "pais_naixement_sexe"),
  fitxer = c(
    "Taula estadistica - Població per país de naixement.zip",
    "Taula estadistica - Població per país de naixement i sexe.zip"
  ),
  id_portal = c("nl93s2aon7", "5xcrmwjp8p"),
  titol = c("Població per país de naixement",
            "Població per país de naixement i sexe"),
  stringsAsFactors = FALSE
)
rutes <- file.path(carpeta, taules$fitxer)

# 1. Comprovar els originals i els seus MD5
stopifnot(all(file.exists(rutes)))
mides <- unname(as.numeric(file.info(rutes)$size))
stopifnot(all(!is.na(mides) & mides > 0))
md5 <- unname(as.character(tools::md5sum(rutes)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

# 2. Llegir Metadata.txt directament del ZIP i convertir Latin-1 a UTF-8
llegir_metadades <- function(ruta) {
  llista <- utils::unzip(ruta, list = TRUE)
  interns <- c("Metadata.txt", "Taula estadistica.csv")
  stopifnot(nrow(llista) == 2L, setequal(llista$Name, interns),
            all(llista$Length > 0))

  n <- llista$Length[match("Metadata.txt", llista$Name)]
  stopifnot(length(n) == 1L, !is.na(n), n <= .Machine$integer.max)
  con <- unz(ruta, "Metadata.txt", open = "rb")
  on.exit(close(con), add = TRUE)
  bytes <- readBin(con, what = "raw", n = as.integer(n))
  stopifnot(length(bytes) == n)
  txt <- iconv(rawToChar(bytes), from = "latin1", to = "UTF-8", sub = NA)
  stopifnot(length(txt) == 1L, !is.na(txt))
  strsplit(txt, "\r\n|\n|\r", perl = TRUE)[[1L]]
}

extreure_camp <- function(linies, etiqueta) {
  trobat <- grep(paste0("^", etiqueta, ":"), linies, value = TRUE)
  stopifnot(length(trobat) == 1L)
  trimws(sub(paste0("^", etiqueta, ":[[:space:]]*"), "", trobat))
}

metadata <- lapply(rutes, llegir_metadades)
urls <- vapply(metadata, extreure_camp, character(1), etiqueta = "Enllac de l'aplicacio")
titols <- vapply(metadata, extreure_camp, character(1), etiqueta = "Titol")
llicencies <- vapply(metadata, extreure_camp, character(1), etiqueta = "Llicencia")
unitats <- vapply(metadata, extreure_camp, character(1), etiqueta = "Unitat")

# El camp 'Data de publicacio' té un espai abans dels dos punts.
publicacions <- vapply(metadata, function(linies) {
  trobat <- grep("^Data de publicacio[[:space:]]*:", linies, value = TRUE)
  stopifnot(length(trobat) == 1L)
  trimws(sub("^Data de publicacio[[:space:]]*:[[:space:]]*", "", trobat))
}, character(1))

urls_esperades <- paste0(
  "https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/",
  taules$id_portal
)
stopifnot(
  identical(urls, urls_esperades),
  identical(titols, taules$titol),
  all(llicencies == "CC BY 4.0"),
  all(unitats == "Nombre"),
  all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$",
            publicacions))
)

# 3. Construir el registre només a partir dels ZIP i Metadata.txt
columnes <- c(
  "id_font", "taula", "id_portal", "titol", "fitxer", "url_origen",
  "ruta_local", "mida_bytes", "md5", "fitxer_metadades",
  "fitxer_dades", "data_publicacio_metadades", "llicencia"
)
registre_esperat <- data.frame(
  id_font = rep("F004-PAIS", 2L),
  taula = taules$taula,
  id_portal = taules$id_portal,
  titol = titols,
  fitxer = taules$fitxer,
  url_origen = urls,
  ruta_local = rutes,
  mida_bytes = as.character(mides),
  md5 = md5,
  fitxer_metadades = rep("Metadata.txt", 2L),
  fitxer_dades = rep("Taula estadistica.csv", 2L),
  data_publicacio_metadades = publicacions,
  llicencia = llicencies,
  stringsAsFactors = FALSE
)
stopifnot(identical(names(registre_esperat), columnes))

# 4. Crear el registre o validar-lo sense reescriure'l
if (file.exists(sortida)) {
  registre <- read.csv(
    sortida,
    colClasses = "character",
    fileEncoding = "UTF-8-BOM",
    na.strings = character(),
    check.names = FALSE
  )
  stopifnot(
    identical(names(registre), columnes),
    nrow(registre) == 2L,
    all(vapply(columnes, function(camp) {
      identical(enc2utf8(registre[[camp]]),
                enc2utf8(registre_esperat[[camp]]))
    }, logical(1)))
  )
  cat("Registre existent: integritat verificada, sense modificacions.\n")
} else {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre_esperat, sortida, row.names = FALSE,
            fileEncoding = "UTF-8")
  cat("Registre de procedència creat.\n")
}

# 5. Resum
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA F004-PAIS\n")
print(data.frame(
  taula = taules$taula,
  fitxer = taules$fitxer,
  mida_KB = round(mides / 1024, 1),
  md5 = md5,
  publicacio_metadades = publicacions,
  row.names = NULL
), row.names = FALSE)
cat("ZIP originals registrats: 2 de 2\n")
cat("Registre:", sortida, "\n")
cat("Origen: URL de cada taula extreta de Metadata.txt.\n")
cat("URL directa dels ZIP: no verificada; exportació manual del portal.\n")
cat("Originals modificats: NO\n")
cat("Control de qualitat pendent de DAT-02.2.\n")
cat("Validació de procedència completada correctament.\n")

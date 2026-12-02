# ==========================================
# DAT-02.3 - Registre de procedència de GEO001
# Font: Idescat i ICGC - Seccions censals
# Període: 2015-2025
# ==========================================

# 1. Localitzar els originals i identificar les anualitats
anys <- 2015:2025
carpeta <- "dades/originals/GEO001"
sortida <- "metadades/registre_procedencia_GEO001.csv"
url <- paste0(
  "https://www.icgc.cat/ca/Geoinformacio-i-mapes/",
  "Dades-i-productes/Geoinformacio-cartografica/Seccions-censals"
)

stopifnot(dir.exists(carpeta))
rutes <- list.files(carpeta, pattern = "\\.zip$",
                    full.names = TRUE, ignore.case = TRUE)
stopifnot(length(rutes) == length(anys))

noms <- basename(rutes)
patro <- "^bseccenv10sh1f1_([0-9]{4})0101_[0-9]+\\.zip$"
stopifnot(all(grepl(patro, noms)))
any_fitxer <- as.integer(sub(patro, "\\1", noms))
stopifnot(setequal(any_fitxer, anys), !anyDuplicated(any_fitxer))

ordre <- order(any_fitxer)
rutes <- rutes[ordre]
noms <- noms[ordre]
any_fitxer <- any_fitxer[ordre]

# 2. Verificar la integritat dels ZIP i els components Shapefile
mides <- unname(file.info(rutes)$size)
stopifnot(all(!is.na(mides) & mides > 0))
md5 <- unname(as.character(tools::md5sum(rutes)))
stopifnot(all(grepl("^[a-f0-9]{32}$", md5)))

comprovar_shp <- function(ruta) {
  contingut <- utils::unzip(ruta, list = TRUE)$Name
  extensions <- tolower(tools::file_ext(contingut))
  bases <- sub("\\.[^.]+$", "", contingut)
  grups <- split(extensions, bases)
  any(vapply(grups, function(x) {
    all(c("shp", "shx", "dbf", "prj") %in% x)
  }, logical(1)))
}
stopifnot(all(vapply(rutes, comprovar_shp, logical(1))))

# 3. Construir el registre de procedència
registre <- data.frame(
  id_font = rep("GEO001", length(anys)),
  any = as.character(any_fitxer),
  data_referencia = paste0(any_fitxer, "-01-01"),
  fitxer = noms,
  url = rep(url, length(anys)),
  ruta_local = rutes,
  mida_bytes = as.character(mides),
  md5 = md5,
  format = rep("ZIP (Shapefile)", length(anys)),
  llicencia = rep("CC BY 4.0", length(anys)),
  via_adquisicio = rep("Descàrrega manual del portal ICGC", length(anys)),
  stringsAsFactors = FALSE
)

# 4. Crear el registre o verificar el ja existent, sense reescriure'l
llegir_registre <- function(ruta) {
  dades <- read.csv(ruta, colClasses = "character",
                    fileEncoding = "UTF-8-BOM", check.names = FALSE,
                    stringsAsFactors = FALSE)
  rownames(dades) <- NULL
  dades
}

if (file.exists(sortida)) {
  stopifnot(identical(llegir_registre(sortida), registre))
  cat("Registre existent: integritat verificada, sense modificacions.\n")
} else {
  dir.create(dirname(sortida), recursive = TRUE, showWarnings = FALSE)
  write.csv(registre, sortida, row.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(identical(llegir_registre(sortida), registre))
  cat("Registre de procedència creat.\n")
}

# 5. Resum final
cat("\nDAT-02.3 - REGISTRE DE PROCEDÈNCIA GEO001\n")
cat("Anualitats:", length(anys), "(2015-2025)\n")
cat("ZIP originals verificats:", length(rutes), "de", length(anys), "\n")
cat("Shapefiles amb SHP, SHX, DBF i PRJ:", length(rutes), "de", length(anys), "\n")
cat("MD5 registrats:", length(md5), "de", length(anys), "\n")
cat("Registre:", sortida, "\n")
cat("Originals modificats: NO\n")
cat("Validació de procedència completada correctament.\n")

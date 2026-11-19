# ==========================================
# DAT-02.1 - Descàrrega de F001-ALT
# Font: Open Data BCN
# Període: 2015-2025
# ==========================================

library(jsonlite)

# 1. Consultar les metadades de la font
api <- paste0(
  "https://opendata-ajuntament.barcelona.cat/",
  "data/api/3/action/package_show?id=",
  "pad_mdba_sexe_edat-1"
)

resposta <- jsonlite::fromJSON(api)

stopifnot(isTRUE(resposta$success))

recursos <- resposta$result$resources

# 2. Seleccionar els CSV del període
anys <- 2015:2025

noms <- paste0(
  anys, "_pad_mdba_sexe_edat-1.csv"
)

seleccio <- recursos[
  recursos$name %in% noms &
    toupper(recursos$format) == "CSV",
]

stopifnot(
  nrow(seleccio) == length(anys),
  !anyDuplicated(seleccio$name)
)

# Ordenar cronològicament
seleccio <- seleccio[
  match(noms, seleccio$name),
]

stopifnot(
  identical(as.character(seleccio$name), noms),
  all(!is.na(seleccio$url)),
  all(nzchar(seleccio$url))
)

# 3. Preparar carpeta
carpeta <- "dades/originals/F001-ALT"

dir.create(
  carpeta,
  recursive = TRUE,
  showWarnings = FALSE
)

# 4. Descarregar fitxers inexistents
for (i in seq_len(nrow(seleccio))) {

  desti <- file.path(
    carpeta, seleccio$name[i]
  )

  if (!file.exists(desti)) {

    temporal <- tempfile(
      tmpdir = carpeta,
      fileext = ".csv"
    )

    tryCatch({
      download.file(
        seleccio$url[i],
        temporal,
        mode = "wb",
        quiet = TRUE
      )

      if (file.info(temporal)$size == 0) {
        stop("Descàrrega buida")
      }

      if (!file.rename(temporal, desti)) {
        stop("No s'ha pogut desar el fitxer")
      }

      cat("Descarregat:", seleccio$name[i], "\n")

    }, error = function(e) {
      unlink(temporal)
      stop("Error amb ", seleccio$name[i],
           ": ", conditionMessage(e))
    })

  } else {
    cat("Ja existeix:", seleccio$name[i], "\n")
  }
}

# 5. Crear resum de comprovació
fitxers <- file.path(carpeta, seleccio$name)

stopifnot(
  all(file.exists(fitxers)),
  all(file.info(fitxers)$size > 0)
)

resum <- data.frame(
  any = anys,
  fitxer = seleccio$name,
  mida_MB = round(
    file.info(fitxers)$size / 1024^2, 2
  ),
  md5 = unname(tools::md5sum(fitxers))
)

print(resum, row.names = FALSE)

cat("\nFitxers disponibles:", nrow(resum), "\n")

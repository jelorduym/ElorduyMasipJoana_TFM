##### DAT-01.4 - Registre de les fonts demografiques D1 #####

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts <- data.frame(
  id_font = c("F001", "F001-ALT"),
  
  organisme = rep(
    "Ajuntament de Barcelona. OMD",
    2
  ),
  
  nom_conjunt = c(
    "Població per sexe i edat quinquennal",
    "Població per sexe i edat"
  ),
  
  url_origen = c(
    paste0(
      "https://opendata-ajuntament.barcelona.cat",
      "/data/ca/dataset/pad_mdba_sexe_edat-q"
    ),
    paste0(
      "https://opendata-ajuntament.barcelona.cat",
      "/data/ca/dataset/pad_mdba_sexe_edat-1"
    )
  ),
  
  dimensions_relacionades = c("D1", "D1"),
  
  variables_candidates = c(
    "SEXE; EDAT_Q; Valor",
    "SEXE; EDAT_1; Valor"
  ),
  
  cobertura_temporal = rep(
    "Recursos publicats 2015-2025",
    2
  ),
  
  periodicitat = rep("Anual", 2),
  
  escala_territorial = rep(
    "AEB; codis de barri i districte",
    2
  ),
  
  desagregacio_sexe = rep("Sí", 2),
  
  canvis_metodologics = rep(
    "Pendent de verificar",
    2
  ),
  
  llicencia = rep(
    "Pendent de verificar",
    2
  ),
  
  estat_verificacio = c(
    "Principal - metadades revisades",
    "Alternativa - metadades revisades"
  ),
  
  observacions = c(
    paste(
      "EDAT_Q; valors inferiors a 5 protegits;",
      "diccionari revisat;",
      "comparabilitat pendent"
    ),
    paste(
      "EDAT_1; valors inferiors a 5 protegits;",
      "diccionari revisat;",
      "comparabilitat pendent"
    )
  ),
  
  stringsAsFactors = FALSE
)

# Verificar que les columnes coincideixen
stopifnot(identical(names(inventari), names(fonts)))

# Incorporar o actualitzar sense duplicar registres
for (i in seq_len(nrow(fonts))) {
  
  posicio <- match(
    fonts$id_font[i],
    inventari$id_font
  )
  
  if (is.na(posicio)) {
    inventari <- rbind(inventari, fonts[i, ])
  } else {
    inventari[posicio, ] <- fonts[i, ]
  }
}

# Desar l'inventari actualitzat
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

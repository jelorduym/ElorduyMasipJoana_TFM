# ==========================================
# DAT-01.4 - Fonts D1: Dades demogràfiques
# ==========================================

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


# ==========================================
# DAT-01.4 - Fonts D2: Capital educatiu
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_d2 <- data.frame(
  id_font = c("F002", "F002-ALT"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD", 2
  ),

  nom_conjunt = c(
    "Població de 16 anys i més per titulació acadèmica i sexe",
    paste(
      "Població de 16 anys i més per titulació acadèmica,",
      "sexe i edat quinquennal"
    )
  ),

  url_origen = c(
    paste0(
      "https://opendata-ajuntament.barcelona.cat/data/ca/dataset/",
      "pad_mdbas_niv-educa-esta_sexe"
    ),
    paste0(
      "https://opendata-ajuntament.barcelona.cat/data/ca/dataset/",
      "pad_mdb_niv-educa-esta_edat-q_sexe"
    )
  ),

  dimensions_relacionades = rep("D2", 2),

  variables_candidates = c(
    "NIV_EDUCA_esta; SEXE; Valor",
    "NIV_EDUCA_esta; EDAT_Q; SEXE; Valor"
  ),

  cobertura_temporal = rep(
    "Recursos publicats 2015-2025", 2
  ),

  periodicitat = rep("Anual", 2),

  escala_territorial = c(
    "Secció censal; AEB; barri; districte",
    "Barri; districte"
  ),

  desagregacio_sexe = rep("Sí", 2),

  canvis_metodologics = rep(
    "Pendent de verificar", 2
  ),

  llicencia = rep(
    "Pendent de verificar", 2
  ),

  estat_verificacio = c(
    "Principal - metadades revisades",
    "Complementària - metadades revisades"
  ),

  observacions = c(
    paste(
      "Població de 16 anys i més;",
      "nivell educatiu registrat;",
      "categoria superior inclou universitaris i CFGS;",
      "valors inferiors a 5 protegits;",
      "comparabilitat pendent"
    ),
    paste(
      "Població de 16 anys i més;",
      "permet seleccionar grups d'edat;",
      "escala de barri;",
      "valors inferiors a 5 protegits;",
      "comparabilitat pendent"
    )
  ),

  stringsAsFactors = FALSE
)

# Verificar que les columnes coincideixen
stopifnot(identical(
  names(inventari),
  names(fonts_d2)
))

# Afegir o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_d2))) {

  posicio <- match(
    fonts_d2$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_d2[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_d2[i, ]
  }
}

# Desar l'inventari
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts F003: Renda i vulnerabilitat
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_renda <- data.frame(
  id_font = c("F003", "F003-ALT"),

  organisme = c(
    "Ajuntament de Barcelona. OMD",
    "Institut Nacional d'Estadística (INE)"
  ),

  nom_conjunt = c(
    "Renda disponible de les llars per càpita",
    "Atles de Distribució de Renda de les Llars"
  ),

  url_origen = c(
    paste0(
      "https://opendata-ajuntament.barcelona.cat/",
      "data/ca/dataset/renda-disponible-llars-bcn"
    ),
    paste0(
      "https://www.ine.es/dyngs/INEbase/es/",
      "operacion.htm?c=Estadistica_C&",
      "cid=1254736177088&",
      "idp=1254735976608&menu=resultados"
    )
  ),

  dimensions_relacionades = rep(
    "Context - renda i vulnerabilitat",
    2
  ),

  variables_candidates = c(
    "Any; Import_Euros",
    paste(
      "Renda neta mitjana per persona;",
      "indicadors de desigualtat i vulnerabilitat",
      "(disponibilitat pendent de verificar)"
    )
  ),

  cobertura_temporal = c(
    "Recursos publicats 2015-2023",
    "Sèrie publicada 2015-2024"
  ),

  periodicitat = c(
    "Anual (actualització irregular)",
    "Anual"
  ),

  escala_territorial = c(
    "Secció censal; barri i districte identificats",
    "Secció censal; districte; municipi"
  ),

  desagregacio_sexe = c(
    "No",
    "Parcial; depèn de l'indicador i escala"
  ),

  canvis_metodologics = rep(
    "Pendent de verificar per al TFM",
    2
  ),

  llicencia = rep(
    "Pendent de verificar",
    2
  ),

  estat_verificacio = c(
    "Contextual - metadades revisades",
    "Alternativa prioritària - metadades revisades"
  ),

  observacions = c(
    paste(
      "Estimació municipal de renda disponible",
      "per persona; sèrie fins a 2023;",
      "sense desagregació per sexe;",
      "comparabilitat territorial i temporal pendent"
    ),
    paste(
      "Renda neta segons metodologia INE;",
      "sèrie fins a 2024;",
      "no equivalent directament a la renda",
      "disponible municipal;",
      "revisar indicadors, llindars de publicació",
      "i harmonització territorial"
    )
  ),

  stringsAsFactors = FALSE
)

# Comprovar l'estructura
stopifnot(identical(
  names(inventari),
  names(fonts_renda)
))

# Incorporar o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_renda))) {
  posicio <- match(
    fonts_renda$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_renda[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_renda[i, ]
  }
}

# Desar l'inventari
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts D3: Origen i transnacionalitzacio
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_d3 <- data.frame(
  id_font = c("F004", "F004-ALT"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD",
    2
  ),

  nom_conjunt = c(
    "Població per lloc de naixement, sexe i edat quinquennal",
    "Població per continent de naixement, sexe i edat quinquennal"
  ),

  url_origen = c(
    paste0(
      "https://opendata-ajuntament.barcelona.cat/data/ca/dataset/",
      "pad_mdb_lloc-naix_edat-q_sexe"
    ),
    paste0(
      "https://opendata-ajuntament.barcelona.cat/data/ca/dataset/",
      "pad_mdb_lloc-naix-continent_edat-q_sexe"
    )
  ),

  dimensions_relacionades = rep("D3", 2),

  variables_candidates = c(
    "LLOC_NAIX; EDAT_Q; SEXE; Valor",
    "LLOC_NAIX_CONTINENT; EDAT_Q; SEXE; Valor"
  ),

  cobertura_temporal = rep(
    "Recursos anuals 2015-2025; validació pendent",
    2
  ),

  periodicitat = rep("Anual", 2),

  escala_territorial = rep(
    "Barri; districte",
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
    "Complementària - metadades revisades"
  ),

  observacions = c(
    paste(
      "Permet distingir població nascuda a Espanya",
      "i a l'estranger;",
      "revisar No consta i valors inferiors a 5;",
      "comparabilitat pendent"
    ),
    paste(
      "Composició per continents de naixement;",
      "Europa inclou Espanya;",
      "no permet separar directament Europa estrangera;",
      "valors inferiors a 5 protegits"
    )
  ),

  stringsAsFactors = FALSE
)

# Comprovar que les columnes coincideixen
stopifnot(identical(
  names(inventari),
  names(fonts_d3)
))

# Afegir o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_d3))) {

  posicio <- match(
    fonts_d3$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_d3[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_d3[i, ]
  }
}

# Verificar identificadors unics
stopifnot(anyDuplicated(inventari$id_font) == 0L)

# Desar l'inventari
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts D4: Estructura de les llars
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_d4 <- data.frame(
  id_font = c("F005", "F005-ALT"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD",
    2
  ),

  nom_conjunt = c(
    "Domicilis per estructura del domicili",
    "Domicilis per nombre de persones"
  ),

  url_origen = c(
    paste0(
      "https://opendata-ajuntament.barcelona.cat/",
      "data/ca/dataset/pad_dom_mdbas_tipus-domicili"
    ),
    paste0(
      "https://opendata-ajuntament.barcelona.cat/",
      "data/ca/dataset/pad_dom_mdbas_n-persones"
    )
  ),

  dimensions_relacionades = rep("D4", 2),

  variables_candidates = c(
    "TIPUS_DOMICILI; Valor",
    "N_PERSONES_AGG; Valor"
  ),

  cobertura_temporal = rep(
    "Serie historica anual; 2015 i 2025 revisats a M1",
    2
  ),

  periodicitat = rep("Anual", 2),

  escala_territorial = rep(
    "Seccio censal; AEB; barri; districte",
    2
  ),

  desagregacio_sexe = c(
    "Parcial; categories per sexe",
    "No"
  ),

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
    "Complementària - metadades revisades"
  ),

  observacions = c(
    paste(
      "Domicilis unipersonals de 18-64 anys;",
      "codis TIPUS_DOMICILI 1 i 2;",
      "exclou persones sense domicili fix;",
      "verificar denominadors i comparabilitat"
    ),
    paste(
      "Domicilis segons nombre de persones;",
      "codi 1 = una persona;",
      "exclou persones sense domicili fix;",
      "sense desagregacio per sexe;",
      "verificar valors absents i comparabilitat"
    )
  ),

  stringsAsFactors = FALSE
)

# Verificar l'estructura de les columnes
stopifnot(identical(
  names(inventari),
  names(fonts_d4)
))

# Incorporar o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_d4))) {

  posicio <- match(
    fonts_d4$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_d4[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_d4[i, ]
  }
}

# Comprovar identificadors unics
stopifnot(anyDuplicated(inventari$id_font) == 0L)

# Desar l'inventari actualitzat
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts D5: Mobilitat i substitucio
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_d5 <- data.frame(
  id_font = c("F006", "F007"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD",
    2
  ),

  nom_conjunt = c(
    paste(
      "Persones immigrants per titulació acadèmica,",
      "nacionalitat i sexe"
    ),
    paste(
      "Persones emigrants per titulació acadèmica,",
      "nacionalitat i sexe"
    )
  ),

  url_origen = c(
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estad%C3%ADstiques/eimxag0tfm"
    ),
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estad%C3%ADstiques/ztp8tiks8r"
    )
  ),

  dimensions_relacionades = rep("D5", 2),

  variables_candidates = rep(
    "Titulacio academica; nacionalitat; sexe; territori; any; persones",
    2
  ),

  cobertura_temporal = rep(
    "1997-2025 segons auditoria M1; validar serie definitiva",
    2
  ),

  periodicitat = rep("Anual", 2),

  escala_territorial = rep(
    "Ciutat; districte",
    2
  ),

  desagregacio_sexe = rep("Sí", 2),

  canvis_metodologics = rep(
    "Pendent de verificar",
    2
  ),

  llicencia = rep(
    "Pendent de verificar a la fitxa",
    2
  ),

  estat_verificacio = c(
    "Principal - entrades - metadades revisades",
    "Principal - sortides - metadades revisades"
  ),

  observacions = c(
    paste(
      "Fluxos d'entrada per capital educatiu;",
      "estudis superiors inclouen universitaris i CFGS;",
      "verificar supressions i denominadors;",
      "no imputar a barri o seccio censal"
    ),
    paste(
      "Fluxos de sortida per capital educatiu;",
      "complementaria de F006 per a substitucio;",
      "verificar supressions i baixes administratives;",
      "no equival a desplacament involuntari"
    )
  ),

  stringsAsFactors = FALSE
)

# Verificar estructura
stopifnot(identical(
  names(inventari),
  names(fonts_d5)
))

# Incorporar o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_d5))) {

  posicio <- match(
    fonts_d5$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_d5[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_d5[i, ]
  }
}

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts D5: Mobilitat interna
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_d5_interna <- data.frame(
  id_font = c("F008", "F009", "F010"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD",
    3
  ),

  nom_conjunt = c(
    paste(
      "Canvis de domicili per titulació acadèmica",
      "i districte de baixa i districte d'alta"
    ),
    paste(
      "Canvis de domicili per sexe",
      "i districte de baixa i districte d'alta"
    ),
    "Canvis de domicili per barri de baixa i barri d'alta"
  ),

  url_origen = c(
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estadistiques/r0xu98ughy"
    ),
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estadistiques/6i4tcqgth5"
    ),
    paste0(
      "https://opendata-ajuntament.barcelona.cat/",
      "data/ca/dataset/pad_cdo_b_barri-des"
    )
  ),

  dimensions_relacionades = rep("D5", 3),

  variables_candidates = c(
    paste(
      "Any; titulacio academica;",
      "districte de baixa; districte d'alta;",
      "nombre de moviments"
    ),
    paste(
      "Any; sexe;",
      "districte de baixa; districte d'alta;",
      "nombre de moviments"
    ),
    "Any; Codi_Barri; CODI_BARRI_DEST; Valor"
  ),

  cobertura_temporal = rep(
    "Serie anual; cobertura 2015-2025 pendent de validar",
    3
  ),

  periodicitat = rep("Anual", 3),

  escala_territorial = c(
    "Districte de baixa i districte d'alta",
    "Districte de baixa i districte d'alta",
    "Barri de baixa i barri d'alta"
  ),

  desagregacio_sexe = c(
    "No",
    "Sí",
    "No"
  ),

  canvis_metodologics = rep(
    "Fluxos padronals subjectes a rectificacions; verificar comparabilitat",
    3
  ),

  llicencia = rep(
    "Pendent de verificar",
    3
  ),

  estat_verificacio = c(
    "Complementària - educació - metadades revisades",
    "Complementària - sexe - metadades revisades",
    "Complementària prioritària - barris - metadades revisades"
  ),

  observacions = c(
    paste(
      "Mobilitat interna segons nivell educatiu;",
      "origen i destinacio per districte;",
      "valors inferiors a 5 protegits amb ..;",
      "no implica desplacament involuntari"
    ),
    paste(
      "Mobilitat interna segons sexe;",
      "origen i destinacio per districte;",
      "valors inferiors a 5 protegits amb ..;",
      "no inclou nivell educatiu"
    ),
    paste(
      "Mobilitat interna entre barris;",
      "Codi_Barri identifica origen;",
      "CODI_BARRI_DEST identifica destinacio;",
      "valors inferiors a 5 protegits amb ..;",
      "verificar delimitacions territorials"
    )
  ),

  stringsAsFactors = FALSE
)

# Verificar les columnes
stopifnot(identical(
  names(inventari),
  names(fonts_d5_interna)
))

# Afegir o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_d5_interna))) {

  posicio <- match(
    fonts_d5_interna$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_d5_interna[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_d5_interna[i, ]
  }
}

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Font D6: Mercat de lloguer
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f011 <- data.frame(
  id_font = "F011",

  organisme = paste(
    "Generalitat de Catalunya.",
    "Estadistica d'habitatge / INCASOL"
  ),

  nom_conjunt = paste(
    "Evolució anual del mercat de lloguer",
    "a Barcelona"
  ),

  url_origen = paste0(
    "https://habitatge.gencat.cat/ca/dades/",
    "indicadors_estadistiques/",
    "estadistiques_de_construccio_i_mercat_immobiliari/",
    "mercat_de_lloguer/",
    "lloguers-barcelona-per-districtes-i-barris/"
  ),

  dimensions_relacionades = "D6",

  variables_candidates = paste(
    "Lloguer contractual EUR/m2/mes;",
    "renda mensual EUR/mes;",
    "superficie mitjana m2;",
    "nombre de contractes"
  ),

  cobertura_temporal = paste(
    "2000-2025;",
    "periode 2015-2025 present als quatre fitxers"
  ),

  periodicitat = "Anual",

  escala_territorial = "Ciutat; districte; barri",

  desagregacio_sexe = "No",

  canvis_metodologics = paste(
    "Verificar comparabilitat temporal;",
    "disponibilitat condicionada per contractes",
    "i geolocalitzacio"
  ),

  llicencia = "Pendent de verificar",

  estat_verificacio = paste(
    "Principal - metadades i fitxers revisats"
  ),

  observacions = paste(
    "Quatre fitxers XLSX anuals;",
    "preu EUR/m2 com a indicador principal;",
    "renda mensual, superficie i contractes complementaris;",
    "valors nd i n.d. en algunes anualitats;",
    "no es publica preu en ambits amb menys de 6 contractes;",
    "suma de barris no sempre coincideix amb total ciutat;",
    "pendent ajust per inflacio i validacio territorial"
  ),

  stringsAsFactors = FALSE
)

# Comprovar les columnes
stopifnot(identical(
  names(inventari),
  names(font_f011)
))

# Afegir o actualitzar F011
posicio <- match(
  font_f011$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f011)
} else {
  inventari[posicio, ] <- font_f011
}

# Comprovar i desar
stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Font D6: Compravendes d'habitatges
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f012 <- data.frame(
  id_font = "F012",

  organisme = paste(
    "Generalitat de Catalunya.",
    "Estadistica d'habitatge"
  ),

  nom_conjunt = paste(
    "Compravendes d'habitatges registrades",
    "a Barcelona per districtes i barris"
  ),

  url_origen = paste0(
    "https://habitatge.gencat.cat/ca/dades/",
    "indicadors_estadistiques/",
    "estadistiques_de_construccio_i_mercat_immobiliari/",
    "estadistica-de-les-compravendes/",
    "compravendes-habitatges-Barcelona/"
  ),

  dimensions_relacionades = "D6",

  variables_candidates = paste(
    "Nombre de compravendes;",
    "habitatge nou lliure i protegit;",
    "habitatge usat;",
    "superficie mitjana m2;",
    "preu mitja total;",
    "preu EUR/m2 construit"
  ),

  cobertura_temporal = paste(
    "Fitxers 2015 i 2025 revisats;",
    "anualitats 2016-2024 pendents de verificar"
  ),

  periodicitat = "Anual i trimestral",

  escala_territorial = "Ciutat; districte; barri",

  desagregacio_sexe = "No",

  canvis_metodologics = paste(
    "Verificar metodologia i comparabilitat temporal;",
    "geolocalitzacio incompleta;",
    "comprovar delimitacions dels barris"
  ),

  llicencia = "Pendent de verificar",

  estat_verificacio = paste(
    "Complementària prioritària -",
    "fitxers 2015 i 2025 revisats"
  ),

  observacions = paste(
    "Preu habitatge usat EUR/m2 com a indicador prioritari;",
    "preu total, superficie i operacions complementaris;",
    "valors n.d. i zeros a revisar;",
    "no agregar preus mitjans per suma;",
    "totals de ciutat no sempre coincideixen amb barris;",
    "pendent ajust per inflacio i validacio territorial"
  ),

  stringsAsFactors = FALSE
)

# Verificar estructura
stopifnot(identical(
  names(inventari),
  names(font_f012)
))

# Afegir o actualitzar F012
posicio <- match(
  font_f012$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f012)
} else {
  inventari[posicio, ] <- font_f012
}

# Verificar i desar
stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Context: Atur registrat
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_atur <- data.frame(
  id_font = c("F013", "F013-ALT"),

  organisme = rep(
    "Ajuntament de Barcelona. OMD / SEPE",
    2
  ),

  nom_conjunt = c(
    "Pes de l'atur",
    "Nombre de persones registrades a l'atur per sexe"
  ),

  url_origen = c(
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estadistiques/av935yrhx9"
    ),
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estadistiques/f4zfy4mdvl"
    )
  ),

  dimensions_relacionades = rep(
    "Context - mercat laboral i vulnerabilitat",
    2
  ),

  variables_candidates = c(
    "Pes de l'atur; territori; mes; any",
    "Persones registrades a l'atur; sexe; territori; mes; any"
  ),

  cobertura_temporal = c(
    "2012-2026/09; 2015-2025 complet",
    "2014-2026/09; 2015-2025 complet"
  ),

  periodicitat = rep("Mensual", 2),

  escala_territorial = rep(
    "Ciutat; districte; barri",
    2
  ),

  desagregacio_sexe = c("No", "Sí"),

  canvis_metodologics = c(
    "Pendent de verificar definicions i comparabilitat",
    paste(
      "Verificar valors decimals i evolucio",
      "de les categories territorials No consta"
    )
  ),

  llicencia = rep("CC BY 4.0", 2),

  estat_verificacio = c(
    "Contextual principal - metadades i fitxer revisats",
    "Complementària - sexe - metadades i fitxer revisats"
  ),

  observacions = c(
    paste(
      "Pes de l'atur sobre poblacio de 16-64 anys;",
      "no equival a taxa EPA;",
      "132 mesos entre 2015 i 2025;",
      "sense valors absents en aquest periode;",
      "verificar criteri d'agregacio anual"
    ),
    paste(
      "Recomptes per dona i home;",
      "132 mesos entre 2015 i 2025;",
      "valors decimals que requereixen verificacio;",
      "valors - a No consta (Districte) fins a 2022;",
      "evitar duplicitats entre nivells territorials"
    )
  ),

  stringsAsFactors = FALSE
)

# Verificar l'estructura
stopifnot(identical(
  names(inventari),
  names(fonts_atur)
))

# Afegir o actualitzar sense duplicats
for (i in seq_len(nrow(fonts_atur))) {

  posicio <- match(
    fonts_atur$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_atur[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_atur[i, ]
  }
}

# Netejar etiquetes internes de fila
rownames(inventari) <- NULL

# Verificar i desar
stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Context: Turistificacio
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f014 <- data.frame(
  id_font = "F014",

  organisme = "Ajuntament de Barcelona. Barcelona Dades",

  nom_conjunt = paste(
    "Habitatges d'ús turístic:",
    "nombre d'habitatges i places"
  ),

  url_origen = paste0(
    "https://portaldades.ajuntament.barcelona.cat/",
    "ca/estadistiques/z1wuyvykvf"
  ),

  dimensions_relacionades = "Context - turistificació",

  variables_candidates = paste(
    "Nombre d'HUT;",
    "nombre de places en HUT;",
    "territori; any"
  ),

  cobertura_temporal = paste(
    "HUT: 2014-2025;",
    "places: 2017-2025;",
    "places per barri: 2020-2025"
  ),

  periodicitat = "Anual (31 de desembre)",

  escala_territorial = paste(
    "Ciutat; districte;",
    "65 dels 73 barris en els CSV"
  ),

  desagregacio_sexe = "No",

  canvis_metodologics = paste(
    "Verificar anys amb valors identics;",
    "barris absents;",
    "valors no disponibles;",
    "comparabilitat temporal"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Contextual prioritària -",
    "metadades i fitxers revisats"
  ),

  observacions = paste(
    "HUT amb llicencia, no oferta efectiva;",
    "CSV de HUT disponible 2015-2025;",
    "places per barri nomes 2020-2025;",
    "2014=2015 i 2016=2017 als HUT;",
    "65 barris inclosos de 73;",
    "els guions no es tractaran com zeros;",
    "2025: discrepancia de 7 HUT i 34 places",
    "entre ciutat i suma de barris;",
    "CSV sense codis territorials;",
    "font de places:",
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estadistiques/ftctbvvqol"
    ),
    "pendent denominador d'habitatges"
  ),

  stringsAsFactors = FALSE
)

# Verificar l'estructura
stopifnot(identical(
  names(inventari),
  names(font_f014)
))

# Afegir o actualitzar F014
posicio <- match(
  font_f014$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f014)
} else {
  inventari[posicio, ] <- font_f014
}

# Netejar etiquetes internes de fila
rownames(inventari) <- NULL

# Comprovar identificadors
stopifnot(anyDuplicated(inventari$id_font) == 0L)

# Desar l'inventari
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Fonts cartografiques de suport
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

fonts_geo <- data.frame(
  id_font = c("GEO001", "GEO002"),

  organisme = c(
    "Idescat i ICGC",
    "Ajuntament de Barcelona. Open Data BCN"
  ),

  nom_conjunt = c(
    "Geometries anuals de les seccions censals",
    "Unitats administratives de Barcelona"
  ),

  url_origen = c(
    "https://idescat.cat/codis/?id=50",
    paste0(
      "https://opendata-ajuntament.barcelona.cat/",
      "data/ca/dataset/20170706-districtes-barris"
    )
  ),

  dimensions_relacionades = rep(
    "Suport cartogràfic - DAT-04",
    2
  ),

  variables_candidates = c(
    "MUNDISSEC; any; geometria",
    "Codis territorials; geometries"
  ),

  cobertura_temporal = c(
    "Anual; 2015-2025 disponible",
    "Cartografia 2025 revisada; verificar altres anys"
  ),

  periodicitat = c(
    "Anual",
    "Segons actualitzacio de les unitats"
  ),

  escala_territorial = c(
    "Seccio censal",
    "Districte; barri; AEB; seccio censal"
  ),

  desagregacio_sexe = rep("No aplica", 2),

  canvis_metodologics = c(
    paste(
      "93 seccions amb canvis geometrics",
      "detectables entre 2015 i 2025;",
      "harmonitzacio pendent"
    ),
    "Verificar la correspondencia temporal de les unitats"
  ),

  llicencia = rep("CC BY 4.0", 2),

  estat_verificacio = c(
    "Font tecnica - extrems 2015 i 2025 auditats",
    "Font tecnica - cartografia 2025 revisada"
  ),

  observacions = c(
    paste(
      "M1: 1068 seccions en ambdos anys;",
      "1068 codis coincidents;",
      "93 geometries amb canvis detectables;",
      "diferencia relativa maxima aproximada 22,6%;",
      "verificacio i harmonitzacio a DAT-04"
    ),
    paste(
      "Font municipal per a limits administratius;",
      "mapa de 2025 utilitzat a la M2;",
      "verificar codis i correspondencies",
      "abans de les unions espacials"
    )
  ),

  stringsAsFactors = FALSE
)

stopifnot(identical(
  names(inventari),
  names(fonts_geo)
))

for (i in seq_len(nrow(fonts_geo))) {

  posicio <- match(
    fonts_geo$id_font[i],
    inventari$id_font
  )

  if (is.na(posicio)) {
    inventari <- rbind(
      inventari,
      fonts_geo[i, ]
    )
  } else {
    inventari[posicio, ] <- fonts_geo[i, ]
  }
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Cadastre residencial (F015)
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f015 <- data.frame(
  id_font = "F015",

  organisme = paste(
    "Dirección General del Catastro;",
    "Ajuntament de Barcelona, Institut Municipal d'Hisenda"
  ),

  nom_conjunt = paste(
    "Nombre, superfície i valor dels locals cadastrals",
    "segons ús i destinació principal"
  ),

  url_origen = paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/ca/dataset/est-cadastre-locals-us-desti"
  ),

  dimensions_relacionades =
    "Context - parc residencial i turistificació; suport D6",

  variables_candidates = paste(
    "Nombre de locals cadastrals d'ús Habitatge;",
    "territori; any; altres usos cadastrals"
  ),

  cobertura_temporal = paste(
    "Sèrie anual amb cobertura 2015-2025;",
    "revisats els CSV de 2015, 2018, 2020, 2021 i 2025"
  ),

  periodicitat = "Anual (IBI a 1 de gener)",

  escala_territorial = paste(
    "Barri (2015); barri i secció censal",
    "(2018, 2020, 2021 i 2025)"
  ),

  desagregacio_sexe = "No aplica",

  canvis_metodologics = paste(
    "Ruptura el 2018 per revisió cadastral",
    "i canvi de classificació;",
    "reclassificació d'HUT el 2021;",
    "sèrie completa no homogènia"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Font auxiliar verificada parcialment;",
    "comparabilitat temporal limitada"
  ),

  observacions = paste(
    "2020: 815075 locals d'ús Habitatge",
    "i 20039 de Turisme i hostaleria;",
    "2021: 824574 i 12189 respectivament;",
    "canvis coherents amb la reclassificació d'HUT,",
    "però no atribuïbles exclusivament a aquesta;",
    "cadastre a 01/01 i F014 a 31/12;",
    "F014 només cobreix 65 barris als CSV examinats;",
    "no assimilar locals cadastrals",
    "a habitatges principals ocupats;",
    "verificar anys i alineació temporal a DAT-02"
  ),

  stringsAsFactors = FALSE
)

stopifnot(identical(
  names(inventari),
  names(font_f015)
))

posicio <- match(
  font_f015$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f015)
} else {
  inventari[posicio, ] <- font_f015
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Transformacio comercial (F016)
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f016 <- data.frame(
  id_font = "F016",

  organisme = paste(
    "Ajuntament de Barcelona.",
    "Direcció de Comerç"
  ),

  nom_conjunt = paste(
    "Cens de locals en planta baixa",
    "destinats a activitat econòmica"
  ),

  url_origen = paste0(
    "https://opendata-ajuntament.barcelona.cat/",
    "data/ca/dataset/",
    "cens-locals-planta-baixa-act-economica"
  ),

  dimensions_relacionades =
    "Context - transformació comercial",

  variables_candidates = paste(
    "Locals actius;",
    "restauració, bars i hotels;",
    "comerç quotidià alimentari;",
    "sectors i grups d'activitat;",
    "barri; districte; secció censal"
  ),

  cobertura_temporal = paste(
    "Edicions 2014, 2016, 2019, 2022 i 2024;",
    "CSV revisats: 2016, 2019, 2022 i 2024"
  ),

  periodicitat =
    "Irregular, segons disponibilitat",

  escala_territorial = paste(
    "Local georeferenciat;",
    "secció censal; barri; districte"
  ),

  desagregacio_sexe = "No",

  canvis_metodologics = paste(
    "2014 no comparable amb 2016;",
    "2016 i 2019 comparables segons metadades;",
    "canvi de l'univers de locals el 2022;",
    "comparacions 2022-2024 condicionades",
    "a l'harmonització de categories"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Contextual exploratòria;",
    "quatre CSV revisats;",
    "comparabilitat condicionada"
  ),

  observacions = paste(
    "Registres totals:",
    "2016=78033, 2019=80554,",
    "2022=66088, 2024=68024;",
    "locals actius:",
    "2016=60265, 2019=61558,",
    "2022=58908, 2024=61875;",
    "73 barris en tots quatre CSV;",
    "2016 inclou 13023 registres",
    "sense informació;",
    "no comparar directament totals",
    "anteriors i posteriors a 2022;",
    "consultar equivalències de",
    "l'informe municipal de 2024;",
    "ús contextual, no indicador causal;",
    "2014 no revisat"
  ),

  stringsAsFactors = FALSE
)

stopifnot(identical(
  names(inventari),
  names(font_f016)
))

posicio <- match(
  font_f016$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f016)
} else {
  inventari[posicio, ] <- font_f016
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Pais de naixement INE (F004-INE)
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_ine <- data.frame(
  id_font = "F004-INE",

  organisme = "Instituto Nacional de Estadística (INE)",

  nom_conjunt = paste(
    "Població per sexe i país de naixement",
    "(principals països), taula 66386"
  ),

  url_origen =
    "https://www.ine.es/jaxiT3/Tabla.htm?t=66386",

  dimensions_relacionades =
    "D3 - Origen i transnacionalització",

  variables_candidates = paste(
    "País de naixement (principals països);",
    "població; sexe; secció censal;",
    "municipi; any"
  ),

  cobertura_temporal = "2021-2025",

  periodicitat = "Anual (1 de gener)",

  escala_territorial = paste(
    "Secció censal; municipi;",
    "província; 1068 seccions",
    "de Barcelona cada any"
  ),

  desagregacio_sexe = "Sí",

  canvis_metodologics = paste(
    "Cens anual de població;",
    "no unir directament amb sèries",
    "padronals anteriors;",
    "verificar geometries entre anys;",
    "només principals països;",
    "España inclou antics territoris espanyols"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Font complementària D3;",
    "CSV 66386 revisat;",
    "2021-2025 verificat"
  ),

  observacions = paste(
    "15 països identificats individualment",
    "incloent Espanya;",
    "5 agrupacions geogràfiques;",
    "21 categories incloent Total;",
    "1068 seccions per any;",
    "sumes territorials i per sexe coherents;",
    "sense símbols no numèrics detectats",
    "a les dades de Barcelona;",
    "verificar interpretació dels zeros;",
    "no permet classificació IDH completa;",
    "agregació a barris pendent de DAT-04;",
    "CSV original:",
    "https://www.ine.es/jaxiT3/files/t/csv_bdsc/66386.csv"
  ),

  stringsAsFactors = FALSE
)

stopifnot(identical(
  names(inventari),
  names(font_ine)
))

posicio <- match(
  font_ine$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_ine)
} else {
  inventari[posicio, ] <- font_ine
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Pais de naixement (F004-PAIS)
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_pais <- data.frame(
  id_font = "F004-PAIS",

  organisme = paste(
    "Ajuntament de Barcelona.",
    "Oficina Municipal de Dades"
  ),

  nom_conjunt = paste(
    "Població per país de naixement",
    "i per país de naixement i sexe"
  ),

  url_origen = paste0(
    "https://portaldades.ajuntament.barcelona.cat/",
    "ca/estad%C3%ADstiques/nl93s2aon7"
  ),

  dimensions_relacionades =
    "D3 - Origen i transnacionalització",

  variables_candidates = paste(
    "País de naixement; població per país;",
    "sexe a escala de ciutat; territori; any"
  ),

  cobertura_temporal =
    "1997-2026; període 2015-2025 disponible",

  periodicitat = "Anual",

  escala_territorial = paste(
    "Ciutat i 10 districtes per país;",
    "només ciutat per país i sexe"
  ),

  desagregacio_sexe =
    "Sí, només a escala de ciutat",

  canvis_metodologics = paste(
    "Revisar categories de país i",
    "comparabilitat temporal;",
    "verificar significat de '..' i '-';",
    "no desagregar artificialment a barris;",
    "no unir directament amb dades de l'INE"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Font complementària D3;",
    "dos CSV revisats;",
    "sense detall de barri"
  ),

  observacions = paste(
    "Països individualitzats a escala",
    "de districte i ciutat;",
    "desagregació per sexe només a ciutat;",
    "complementa F004-INE per detall de país",
    "i cobertura temporal;",
    "conservar F004 i F004-ALT per barris;",
    "font amb sexe:",
    paste0(
      "https://portaldades.ajuntament.barcelona.cat/",
      "ca/estad%C3%ADstiques/5xcrmwjp8p"
    )
  ),

  stringsAsFactors = FALSE
)

stopifnot(identical(
  names(inventari),
  names(font_pais)
))

posicio <- match(
  font_pais$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_pais)
} else {
  inventari[posicio, ] <- font_pais
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - IPC per a preus reals (F017)
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

font_f017 <- data.frame(
  id_font = "F017",

  organisme =
    "Instituto Nacional de Estadística (INE)",

  nom_conjunt = paste(
    "Índex de preus de consum.",
    "Índexs provincials: general i grups",
    "ECOICOP ver.2. Mitjanes anuals.",
    "Taula 76154"
  ),

  url_origen =
    "https://www.ine.es/jaxiT3/Tabla.htm?t=76154",

  dimensions_relacionades =
    "D6 - Mercat de l'habitatge; suport inflació",

  variables_candidates = paste(
    "IPC general;",
    "mitjana anual;",
    "província; any;",
    "base 2025=100"
  ),

  cobertura_temporal = paste(
    "2002-2025 al CSV revisat;",
    "2015-2025 complet"
  ),

  periodicitat = "Anual (mitjana anual)",

  escala_territorial =
    "Província de Barcelona (08)",

  desagregacio_sexe = "No aplica",

  canvis_metodologics = paste(
    "Sèrie publicada en base 2025;",
    "grups ECOICOP ver.2;",
    "utilitzar l'índex general",
    "en una base comuna;",
    "no barrejar sèries de bases diferents"
  ),

  llicencia = "CC BY 4.0",

  estat_verificacio = paste(
    "Font auxiliar D6;",
    "CSV 76154 revisat;",
    "2015-2025 complet i verificat"
  ),

  observacions = paste(
    "CSV amb 336 registres i 5 columnes;",
    "13 grups ECOICOP i índex general;",
    "24 anys disponibles, 2002-2025;",
    "seleccionar província 08 Barcelona,",
    "Índice general i Media anual;",
    "11 observacions entre 2015 i 2025;",
    "sense duplicats ni valors absents",
    "a l'índex general;",
    "IPC 2015=79,185; 2025=100;",
    "CSV separat per punt i coma,",
    "coma decimal i codificació Windows-1252;",
    "deflactor provincial comú per als barris;",
    "expressar preus nominals en euros de 2025;",
    "preu real=preu nominal*100/IPC anual;",
    "aplicar a F011 i F012 durant IND-01;",
    "conservar també els preus nominals;",
    "no interpretar com a índex específic",
    "del mercat immobiliari"
  ),

  stringsAsFactors = FALSE
)

# Verificar l'estructura
stopifnot(identical(
  names(inventari),
  names(font_f017)
))

# Afegir o actualitzar F017
posicio <- match(
  font_f017$id_font,
  inventari$id_font
)

if (is.na(posicio)) {
  inventari <- rbind(inventari, font_f017)
} else {
  inventari[posicio, ] <- font_f017
}

rownames(inventari) <- NULL

stopifnot(anyDuplicated(inventari$id_font) == 0L)

# Desar l'inventari
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ==========================================
# DAT-01.4 - Auditoria completa F012
# Compravenda d'habitatges 2015-2025
# ==========================================

ruta <- "metadades/inventari_fonts.csv"

inventari <- read.csv(
  ruta,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8",
  check.names = FALSE
)

posicio <- match("F012", inventari$id_font)

stopifnot(!is.na(posicio))

# Actualitzar cobertura temporal
inventari$cobertura_temporal[posicio] <-
  paste(
    "2015-2025;",
    "11 fitxers anuals revisats"
  )

# Actualitzar estat de verificacio
inventari$estat_verificacio[posicio] <-
  paste(
    "Font principal D6;",
    "11 fitxers anuals verificats;",
    "cobertura territorial completa;",
    "preus parcialment disponibles"
  )

# Incorporar els resultats de l'auditoria
nota_auditoria <- paste(
  "Auditoria completa F012:",
  "2015-2025;",
  "73 barris i 10 districtes cada any;",
  "full 4tXX_acum per a 2015-2024",
  "i full 2025 per al darrer any;",
  "formats xls i xlsx;",
  "803 observacions potencials barri-any;",
  "783 preus positius d'habitatge usat;",
  "18 preus zero i 2 n.d.;",
  "67 barris amb preus positius",
  "tots els anys;",
  "68 barris amb preus positius",
  "als dos anys extrems;",
  "incidencies als barris",
  "12, 42, 47, 54, 56 i 58;",
  "zeros i n.d. no interpretables",
  "com a preus reals;",
  "conservar nombre de compravendes;",
  "unions mitjancant codi de barri;",
  "diferencies entre total municipal",
  "i suma de barris per geolocalitzacio;",
  "preu per m2 construit d'habitatge usat",
  "com a indicador prioritari;",
  "ajust per inflacio amb F017;",
  "tractament de valors absents a DAT-03"
)

# Afegir la nota sense duplicar-la
if (!grepl(
  "Auditoria completa F012:",
  inventari$observacions[posicio],
  fixed = TRUE
)) {
  inventari$observacions[posicio] <- paste(
    inventari$observacions[posicio],
    nota_auditoria,
    sep = " | "
  )
}

# Comprovacions
stopifnot(anyDuplicated(inventari$id_font) == 0L)
stopifnot(sum(inventari$id_font == "F012") == 1L)

# Desar l'inventari actualitzat
write.csv(
  inventari,
  ruta,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

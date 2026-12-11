# ============================================================
# INT-01.4 - Integracio de D3: lloc de naixement (25-39 anys)
# Font: F004. Denominador: poblacio 25-39 anys validada a INT-01.2.
# Ambit: 73 barris, 2015-2025; detall per sexe i total de barri.
# Les categories 4 (resta UE) i 5 (resta del mon) s'agrupen
# sense imputar registres absents ni valors protegits.
# Originals i registres: nomes lectura; no modifica IND-01.1.
# ============================================================

local({
  anys <- 2015:2025
  ruta_s <- "dades/intermedies/INT-01_02_components_D1_D2_sexe.rds"
  ruta_b <- "dades/intermedies/INT-01_03_components_D1_D2_D4_D6_barri.rds"
  ruta_reg <- "metadades/registre_procedencia_F004.csv"
  stopifnot(all(file.exists(c(ruta_s, ruta_b, ruta_reg))))
  s <- readRDS(ruta_s)
  b <- readRDS(ruta_b)
  llegir_csv <- function(ruta) {
    read.csv(ruta, colClasses = "character", fileEncoding = "UTF-8-BOM",
             na.strings = character(), check.names = FALSE)
  }
  codi2 <- function(x) {
    x <- trimws(as.character(x))
    stopifnot(all(!is.na(x) & grepl("^[0-9]{1,2}$", x)))
    sprintf("%02d", as.integer(x))
  }
  clau <- function(d, sexe = TRUE) {
    if (sexe) paste(d$any, d$Codi_Barri, d$SEXE, sep = "|")
    else paste(d$any, d$Codi_Barri, sep = "|")
  }
  s$any <- as.integer(as.character(s$any))
  b$any <- as.integer(as.character(b$any))
  s$Codi_Barri <- codi2(s$Codi_Barri)
  b$Codi_Barri <- codi2(b$Codi_Barri)
  s$Codi_Districte <- codi2(s$Codi_Districte)
  b$Codi_Districte <- codi2(b$Codi_Districte)
  s$SEXE <- as.character(s$SEXE)
  stopifnot(nrow(s) == 1606L, nrow(b) == 803L,
            all(s$any %in% anys), all(b$any %in% anys),
            !anyDuplicated(clau(s)), !anyDuplicated(clau(b, FALSE)),
            all(s$SEXE %in% c("1", "2")),
            all(is.finite(s$poblacio_25_39) & s$poblacio_25_39 > 0),
            all(is.finite(b$poblacio_25_39) & b$poblacio_25_39 > 0))

  r <- llegir_csv(ruta_reg)
  stopifnot(all(c("id_font", "any", "ruta_local", "md5") %in% names(r)))
  r <- r[match(as.character(anys), r$any), , drop = FALSE]
  stopifnot(nrow(r) == 11L, identical(r$any, as.character(anys)),
            all(r$id_font == "F004"),
            all(file.exists(r$ruta_local)),
            identical(unname(as.character(tools::md5sum(r$ruta_local))), r$md5))

  # Les 6 cel.les esperades per grup son 2 llocs de naixement x 3 edats.
  llegir_any <- function(i) {
    any_ref <- anys[i]
    d <- llegir_csv(r$ruta_local[i])
    camps <- c("Data_Referencia", "Codi_Districte", "Codi_Barri",
               "Valor", "LLOC_NAIX", "EDAT_Q", "SEXE")
    stopifnot(all(camps %in% names(d)),
              identical(unique(d$Data_Referencia),
                        sprintf("%d-01-01", any_ref)),
              all(d$LLOC_NAIX %in% as.character(1:6)),
              all(d$EDAT_Q %in% as.character(0:21)),
              all(d$SEXE %in% c("1", "2")),
              all(grepl("^[0-9]+$", d$Valor) | d$Valor == ".."))
    d$Codi_Barri <- codi2(d$Codi_Barri)
    d$Codi_Districte <- codi2(d$Codi_Districte)
    d <- d[d$LLOC_NAIX %in% c("4", "5") &
             d$EDAT_Q %in% as.character(5:7), , drop = FALSE]
    d$any <- any_ref
    camps_clau <- c("any", "Codi_Barri", "SEXE", "LLOC_NAIX", "EDAT_Q")
    k <- do.call(paste, c(d[camps_clau], sep = "|"))
    stopifnot(!anyDuplicated(k))
    base_any <- s[s$any == any_ref,
                  c("any", "Codi_Districte", "Codi_Barri", "SEXE")]
    stopifnot(nrow(base_any) == 146L)
    cat_edat <- expand.grid(LLOC_NAIX = c("4", "5"),
                            EDAT_Q = as.character(5:7),
                            stringsAsFactors = FALSE)
    graella <- merge(base_any, cat_edat, by = NULL)
    k_g <- do.call(paste, c(graella[camps_clau], sep = "|"))
    pos <- match(k_g, k)
    v <- d$Valor[pos]
    numeric <- !is.na(v) & grepl("^[0-9]+$", v)
    proteg <- !is.na(v) & v == ".."
    absent <- is.na(v)
    stopifnot(nrow(graella) == 876L, all(numeric | proteg | absent),
              all(is.na(pos) == absent),
              all(is.na(pos) | graella$Codi_Districte ==
                    d$Codi_Districte[pos]))
    val <- rep(0, length(v))
    val[numeric] <- as.numeric(v[numeric])
    graella$numeric <- as.integer(numeric)
    graella$protegit <- as.integer(proteg)
    graella$absent <- as.integer(absent)
    graella$suma <- val
    g <- aggregate(graella[c("numeric", "protegit", "absent", "suma")],
                   by = graella[c("any", "Codi_Barri", "SEXE", "LLOC_NAIX")],
                   FUN = sum)
    stopifnot(nrow(g) == 292L,
              all(g$numeric + g$protegit + g$absent == 3L))
    g
  }
  cat_data <- do.call(rbind, lapply(seq_along(anys), llegir_any))
  rownames(cat_data) <- NULL
  stopifnot(nrow(cat_data) == 3212L)
  k_s <- clau(s)
  for (codi in c("4", "5")) {
    z <- cat_data[cat_data$LLOC_NAIX == codi, , drop = FALSE]
    pos <- match(k_s, clau(z))
    stopifnot(!anyNA(pos), !anyDuplicated(clau(z)))
    complet <- z$numeric[pos] == 3L
    nom <- if (codi == "4") "poblacio_25_39_nascuda_resta_UE_F004" else
      "poblacio_25_39_nascuda_resta_mon_F004"
    s[[nom]] <- ifelse(complet, z$suma[pos], NA_real_)
  }
  a <- s$poblacio_25_39_nascuda_resta_UE_F004
  m <- s$poblacio_25_39_nascuda_resta_mon_F004
  s$poblacio_25_39_nascuda_fora_Espanya_F004 <-
    ifelse(is.finite(a) & is.finite(m), a + m, NA_real_)
  s$D3_fora_Espanya_25_39_pct <-
    100 * s$poblacio_25_39_nascuda_fora_Espanya_F004 / s$poblacio_25_39
  stopifnot(sum(!is.na(s$D3_fora_Espanya_25_39_pct)) == 1390L,
            all(s$D3_fora_Espanya_25_39_pct[
              !is.na(s$D3_fora_Espanya_25_39_pct)] >= 0),
            all(s$D3_fora_Espanya_25_39_pct[
              !is.na(s$D3_fora_Espanya_25_39_pct)] <= 100))

  # Total de barri nomes quan hi ha numeradors complets als dos sexes.
  camp_s <- "poblacio_25_39_nascuda_fora_Espanya_F004"
  tmp <- aggregate(data.frame(
    suma = ifelse(is.na(s[[camp_s]]), 0, s[[camp_s]]),
    sexes = as.integer(!is.na(s[[camp_s]]))),
    by = s[c("any", "Codi_Barri")], FUN = sum)
  pos_b <- match(clau(b, FALSE), clau(tmp, FALSE))
  stopifnot(nrow(tmp) == 803L, !anyNA(pos_b))
  b[[camp_s]] <- ifelse(tmp$sexes[pos_b] == 2L,
                         tmp$suma[pos_b], NA_real_)
  b$D3_sexes_disponibles <- tmp$sexes[pos_b]
  b$D3_fora_Espanya_25_39_pct <- 100 * b[[camp_s]] / b$poblacio_25_39
  stopifnot(all(b$D3_sexes_disponibles %in% 0:2),
            all(is.na(b[[camp_s]]) == (b$D3_sexes_disponibles != 2L)),
            all(b$D3_fora_Espanya_25_39_pct[
              !is.na(b$D3_fora_Espanya_25_39_pct)] <= 100),
            sum(!is.na(b$D3_fora_Espanya_25_39_pct)) == 683L)

  resum <- do.call(rbind, lapply(anys, function(any_ref) {
    x <- s[s$any == any_ref, ]
    y <- b[b$any == any_ref, ]
    data.frame(any = any_ref, grups_barri_sexe = nrow(x),
               disponibles_D3_sexe = sum(!is.na(x$D3_fora_Espanya_25_39_pct)),
               barris_D3_amb_dos_sexes =
                 sum(!is.na(y$D3_fora_Espanya_25_39_pct)))
  }))
  rownames(resum) <- NULL
  stopifnot(nrow(resum) == 11L,
            sum(resum$disponibles_D3_sexe) == 1390L,
            sum(resum$barris_D3_amb_dos_sexes) == 683L)

  # Outputs nous: no alterar IND-01.1 ni reescriure'n versions diferents.
  escriure <- function(d, ruta) {
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.rds$", ruta)) {
      if (file.exists(ruta)) {
        if (!identical(readRDS(ruta), d)) stop("RDS existent diferent: ", ruta)
      } else saveRDS(d, ruta)
    } else {
      tmp <- tempfile(fileext = ".csv")
      on.exit(unlink(tmp), add = TRUE)
      write.csv(d, tmp, row.names = FALSE, fileEncoding = "UTF-8")
      if (file.exists(ruta)) {
        if (!identical(readLines(tmp, warn = FALSE, encoding = "UTF-8"),
                       readLines(ruta, warn = FALSE, encoding = "UTF-8"))) {
          stop("CSV existent diferent: ", ruta)
        }
      } else if (!file.copy(tmp, ruta)) stop("Error escrivint: ", ruta)
    }
  }
  ruta_s_out <- "dades/intermedies/INT-01_04_components_D3_sexe.rds"
  ruta_b_out <- "dades/intermedies/INT-01_04_components_D1_D2_D3_D4_D6_barri.rds"
  ruta_c <- "metadades/INT-01_04_resum_cobertura_D3.csv"
  escriure(s, ruta_s_out)
  escriure(b, ruta_b_out)
  escriure(resum, ruta_c)

  cat("INT-01.4 - INTEGRACIO D3 (ORIGEN 25-39 ANYS)\n")
  print(resum, row.names = FALSE)
  cat("D3 per sexe:", sum(!is.na(s$D3_fora_Espanya_25_39_pct)), "de 1606\n")
  cat("D3 total de barri:", sum(!is.na(b$D3_fora_Espanya_25_39_pct)), "de 803\n")
  cat("Resultats:\n", ruta_s_out, "\n", ruta_b_out, "\n", ruta_c, "\n", sep = "")
  cat("Sense imputacions; originals i resultats IND-01.1 intactes.\n")
})

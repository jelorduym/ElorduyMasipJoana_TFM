# TFM · Guia de reproducció de M3 (15/12/2026)

## Abast i resultat de la validació

Projecte quantitatiu de Barcelona (2015–2025), principalment a escala dels 73 barris (803 observacions barri–any) i amb D5 a escala dels 10 districtes. Les anàlisis simultànies de cinc dimensions es basen, quan escau, en 53 barris complets. ANA-09 (renda/atur) i ANA-10 (mobilitat per titulació) són complements descriptius **fora del nucli de la PCA**.

El 15/12/2026 s'ha validat la reconstrucció del circuit analític principal en una còpia independent del repositori local, a partir dels originals conservats:

| Comprovació | Resultat |
|---|---|
| Entorn | R 4.6.1 (ucrt), Windows 11 x64, renv 1.3.1 |
| Dependències | 44 paquets restaurats des de memòria cau; `renv::status()` sense incoherències |
| Originals | 196 fitxers amb MD5 idèntic als originals conservats |
| Execució | 32 scripts en ordre de dependència, sense reutilitzar RDS ni sortides de referència |
| Sortides | 101 fitxers CSV i PNG comparats; **101 MD5 idèntics**, 0 discrepàncies i 0 absències |

La validació cobreix aquest circuit analític en l'entorn utilitzat. No és una comprovació de la redescàrrega de totes les fonts, de l'execució de tots els scripts d'adquisició i diagnòstic ni de la portabilitat binària en un altre equip o sistema operatiu. Els 196 originals i les 101 sortides són conjunts diferents de fitxers.

## 1. Preparar una còpia de validació

Obriu una còpia independent del repositori (preferentment la versió de lliurament identificada mitjançant l'etiqueta Git de M3). Treballeu sempre des de l'**arrel d'aquesta còpia**, amb el projecte corresponent obert a RStudio. No executeu els passos de neteja sobre el projecte de treball original.

- Els originals són a `dades/originals/`, i no es distribueixen amb Git. Recupereu-los a partir de l'inventari i dels registres de procedència de `metadades/`, o copieu-hi el conjunt conservat amb la mateixa estructura. Si un original es torna a descarregar, contrasteu-ne la versió i l'MD5 amb la procedència registrada.
- Comproveu el conjunt de fitxers i les empremtes MD5 de la còpia contra el conjunt de referència conservat. En la prova, els 196 fitxers coincidien.
- Les carpetes `dades/intermedies/` i `dades/processades/` han de començar sense bases derivades reutilitzables. En una còpia nova no hi ha RDS versionats.
- Conserveu separadament les sortides de referència de `resultats/`, fora de la còpia que executarà els scripts. Creeu de nou, si cal, les carpetes buides `resultats/taules/` i `resultats/figures/VIS-01/`.
- Separeu també els CSV derivats de `metadades/` amb prefixos `DAT-03_06`, `DAT-03_07`, `DAT-03_08`, `INT-01_`, `IND-01_` i `ANA-` (22 fitxers a la prova efectuada). **Conserveu** l'inventari, els registres de procedència, els controls que actuen com a entrades i `validacio_reproductibilitat_M3.csv`. No esborreu els fitxers de referència.
- Reinicieu R sense restaurar cap espai de treball anterior. Comproveu directori, versió i dependències:

```r
getwd()
ls()
R.version.string
renv::restore()
renv::status()
sessionInfo()
```

En la validació, `renv::status()` va retornar «No issues found -- the project is in a consistent state.». Aquesta comprovació és necessària, però per si sola no acredita la reproducció de l'anàlisi.

## 2. Reconstruir el circuit analític

DAT-01/02 documenta l'adquisició i el control de les fonts. Una vegada disponibles els originals verificats, executeu els 32 scripts següents en l'ordre indicat. Els scripts es llegeixen en UTF-8 i cadascun s'executa en un entorn local nou; així no depenen d'objectes creats pel script anterior a la consola. No cal executar ANA-06, ja que no es construeix un índex compost. La sincronització amb TeXworks es desactiva durant la prova.

```r
local({
  Sys.unsetenv("TFM_LATEX_DIR")
  scripts <- c(
    "scripts/DAT-03_02_denominadors_demografics.R",
    "scripts/DAT-03_03_harmonitzacio_F001.R",
    "scripts/DAT-03_03_denominadors_AEB.R",
    "scripts/DAT-03_03_contrast_F001_denominadors.R",
    "scripts/DAT-03_04_validesa_agregats_F001.R",
    "scripts/DAT-03_06_diagnostic_denominador_D2.R",
    "scripts/DAT-03_07_alternativa_denominador_D2.R",
    "scripts/DAT-03_08_consolidacio_denominador_D2.R",
    "scripts/INT-01_01_base_territorial.R",
    "scripts/INT-01_02_integracio_D1_D2.R",
    "scripts/INT-01_03_integracio_D4_D6.R",
    "scripts/INT-01_04_integracio_D3.R",
    "scripts/INT-01_05_integracio_D5.R",
    "scripts/IND-01_01_indicadors_nucli.R",
    "scripts/IND-01_02_ampliacio_D3_D5_IPC.R",
    "scripts/ANA-01_01_analisi_descriptiva_i_temporal.R",
    "scripts/ANA-01_02_coevolucio_i_sensibilitat.R",
    "scripts/ANA-02_01_mapes_canvi_barris_i_districtes.R",
    "scripts/ANA-02_02_contrastos_territorials.R",
    "scripts/ANA-03_01_fluxos_residencials_i_sexe.R",
    "scripts/ANA-04_01_condicions_inicials_i_canvis.R",
    "scripts/ANA-05_01_estructura_i_redundancia_dimensions.R",
    "scripts/ANA-07_01_robustesa_mostra_i_territori.R",
    "scripts/ANA-08_01_sexe_i_subperiodes.R",
    "scripts/ANA-09_01_context_atur_F013.R",
    "scripts/ANA-09_02_context_renda_F003.R",
    "scripts/ANA-09_03_contrast_context_D6.R",
    "scripts/ANA-09_04_validacio_F013_F003_ALT.R",
    "scripts/ANA-09_05_contrast_publicacio_RDL_2021.R",
    "scripts/ANA-10_01_pilot_mobilitat_educativa_F008.R",
    "scripts/ANA-10_02_trajectoria_i_figura_F008.R",
    "scripts/VIS-01_01_regeneracio_figures_estil_UOC.R"
  )
  stopifnot(length(scripts) == 32L, all(file.exists(scripts)))
  for (fitxer in scripts) {
    message("Executant: ", fitxer)
    source(fitxer, local = new.env(parent = globalenv()), encoding = "UTF-8")
  }
})
renv::status()
```

La seqüència inclou harmonització i denominadors (DAT-03), integració territorial (INT-01), indicadors anuals (IND-01), anàlisi i sensibilitat (ANA-01/02/03/04/05/07/08), context i mobilitat educativa (ANA-09/10) i visualització final (VIS-01). No és una execució indiscriminada dels scripts del repositori.

Si un script retorna un error, investigueu-lo abans de continuar. Alguns scripts poden rebutjar una sortida existent amb contingut diferent en comptes de sobreescriure-la. No forceu la regeneració eliminant resultats consolidats del projecte original.

## 3. Comparar les sortides regenerades

El registre [`metadades/validacio_reproductibilitat_M3.csv`](../metadades/validacio_reproductibilitat_M3.csv) conté la ruta relativa de cada sortida comparada (`fitxer`), la seva empremta original (`md5_referencia`), l'empremta obtinguda durant la validació (`md5_regenerat`) i l'estat de coincidència (`coincidencia`).

Des de l'arrel de la còpia:

```r
local({
  registre <- read.csv(
    "metadades/validacio_reproductibilitat_M3.csv",
    colClasses = "character",
    fileEncoding = "UTF-8",
    check.names = FALSE
  )
  stopifnot(nrow(registre) == 101L,
            !anyDuplicated(registre$fitxer),
            all(file.exists(registre$fitxer)))
  actual <- unname(tools::md5sum(registre$fitxer))
  coincideix <- !is.na(actual) & actual == registre$md5_referencia
  print(table(coincideix))
  print(registre[!coincideix, c("fitxer", "md5_referencia")])
  stopifnot(all(coincideix),
            identical(actual, registre$md5_regenerat))
})
```

La comparació efectuada el 15/12/2026 va donar 101 coincidències exactes. Durant la prova es van detectar tres diferències en les figures de nivell D2, que es van resoldre fixant l'ordre de la guia cromàtica, explicitant els separadors numèrics i corregint les dependències de funcions de `ggplot2`. La comparació final no va detectar cap diferència; no es van alterar els valors estadístics. Les diferències binàries de PNG en altres entorns poden requerir una comprovació addicional de la versió de paquets, el dispositiu gràfic i la configuració regional.

## Dependències de les anàlisis complementàries

`ANA-09_01` utilitza F013; `ANA-09_02` utilitza F003, F001-DEN i F017; `ANA-09_03` necessita les dues sortides anteriors i els indicadors D6; `ANA-09_04` incorpora el contrast F003-ALT i la sensibilitat de F013; `ANA-09_05` contrasta cinc xifres nominals de l'informe municipal de 2021 amb la sortida d'ANA-09.2. `ANA-10_01` tracta els originals F008 i F009; `ANA-10_02` analitza la taula d'ANA-10.1 i en genera la figura anual.

### Sortides verificades

| Script | Ruta de sortida | Registres / controls comunicats |
|---|---|---|
| ANA-09.1 | `resultats/taules/ANA-09_01_F013_serie_anual.csv` | 924 territori–any; mitjanes de 12 mesos |
| ANA-09.2 | `resultats/taules/ANA-09_02_F003_renda_ponderada_anual.csv` | 756 territori–any, 2015–2023 |
| ANA-09.3 | `resultats/taules/ANA-09_03_contrast_context_D6_barris.csv` i `ANA-09_03_correlacions_exploratories.csv` | Contrastos exploratoris; base de barris variable segons parella |
| ANA-09.4 | `resultats/taules/ANA-09_04_contrast_F003_F003-ALT.csv` i `ANA-09_04_sensibilitat_F013.csv` | Contrast de rangs INE; mitjana vs desembre |
| ANA-09.5 | `resultats/taules/ANA-09_05_contrast_publicacio_RDL_2021.csv` | **5 observacions**, validat 14/12/2026 |
| ANA-10.1 | `resultats/taules/ANA-10_01_F008_categories_anuals.csv`, `ANA-10_01_F008_saldos_interdistrictals.csv`, `ANA-10_01_F008_contrast_F009.csv` | 3.300 cel·les verificades, 11 anys |
| ANA-10.2 | `resultats/taules/ANA-10_02_trajectoria_interdistrictal_F008.csv` i `resultats/figures/VIS-01/ANA-10_02_perfil_educatiu_interdistrictal.png` | **11 anys**, validat 14/12/2026 |

Els noms sense prefix de carpeta a la taula anterior es troben igualment a `resultats/taules/`.

## Interpretació i comprovacions

- **F013:** mantenir l'etiqueta *pes de l'atur*, no taxa EPA. La síntesi anual és la mitjana dels dotze percentatges mensuals; es requereix prudència amb possibles canvis de definició.
- **F003:** l'agregació ponderada és una estimació derivada per barri; no equival als imports municipals publicats. Per al 2021, l'ANA-09.5 obté Barcelona **21.916,55 €** enfront de **21.642 €** publicats (+1,27 %), i diferències majors en alguns barris. F003 només arriba al 2023 i F003-ALT és un contrast de rangs, no una extensió equivalent de la sèrie. Les correlacions amb aquesta renda depenen de l'estimació derivada; el contrast entre nivells inicials de renda i canvi de lloguer utilitza renda de 2015 i canvi 2015–2025, mentre que el contrast entre els dos canvis utilitza 2015–2023.
- **F008:** tres categories completes de sis; els percentatges sobre les tres seleccionades no són proporcions sobre tots els moviments. El perfil universitaris/CFGS entre districtes passa del **46,81 %** (2015) al **53,30 %** (2025) sobre aquest denominador, amb trajectòria no monòtona. Els totals de F008 i F009 no acrediten el mateix univers estadístic.
- **Cartografia:** GEO002 no prova la invariància temporal dels límits; no interpretar els mapes sobre geometria comuna com a reconstruccions dels límits històrics.
- **Causalitat:** els resultats són descriptius; saldos interdistrictals nuls a ciutat no proven la completitud exhaustiva ni el caràcter voluntari dels moviments.

## Figures i coherència amb la memòria

`VIS-01_01_regeneracio_figures_estil_UOC.R` genera i registra 20 figures. La imatge `ANA-10_02_perfil_educatiu_interdistrictal.png`, escrita també a `resultats/figures/VIS-01/`, és una figura addicional generada per ANA-10.2. No s'ha d'afegir manualment al CSV de registre de VIS-01.

La carpeta de TeXworks és independent del projecte R. Les figures regenerades de `resultats/figures/VIS-01/` corresponen a les còpies de `figures/mapes/` i `figures/grafics/` del projecte LaTeX. La prova es va efectuar amb la sincronització automàtica desactivada. Després de la comparació final, els PNG de referència ja són idèntics als regenerats; es poden utilitzar les còpies verificades per recompilar la memòria.

La cartografia és descriptiva: no s'han aplicat proves formals d'autocorrelació espacial ni s'infereix l'existència d'agrupaments estadísticament significatius.

## Git, fonts i llicències

Versionar scripts, metadades i resultats seleccionats, incloses les 11 taules CSV d'ANA-09/10, les figures, la guia i el registre de validació MD5. No versionar originals, RDS intermedis, còpies de seguretat de PNG, ZIP de treball ni PDF temporals. La versió lliurada s'identifica amb una etiqueta Git; l'historial manté el detall tècnic dels canvis.

Els originals s'identifiquen per inventari i registres MD5; cal respectar les seves condicions de reutilització. La validació de l'anàlisi no substitueix els controls de qualitat conceptual i de comparabilitat de les fonts.

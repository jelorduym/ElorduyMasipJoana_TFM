# TFM · Guia de reproducció de M3 (revisada el 14/12/2026)

## Abast i prudència metodològica

Projecte quantitatiu de Barcelona (2015–2025), principalment a escala dels 73 barris (803 observacions barri–any) i amb D5 a escala dels 10 districtes. Les anàlisis simultànies de cinc dimensions es basen, quan escau, en 53 barris complets. ANA-09 (renda/atur) i ANA-10 (mobilitat per titulació) són complements descriptius **fora del nucli de la PCA**.

Aquesta guia documenta dependències i sortides parcials verificades. **No acredita una reconstrucció de principi a fi en una sessió neta** ni la redescàrrega integral dels originals.

## Carpeta de treball i entorn

Executar R des de l'**arrel del projecte**. Les fonts originals estan a `dades/originals/` i els intermedis a `dades/intermedies/` o `dades/processades/`, carpetes excloses de Git. La procedència, els MD5 i els controls de qualitat s'emmagatzemen a `metadades/`. Les sortides de les anàlisis es desen a `resultats/taules/` i `resultats/figures/VIS-01/`.

`renv.lock` registra les dependències. El 14/12/2026, després d'executar ANA-09.5 i ANA-10.2, `renv::status()` va retornar «No issues found -- the project is in a consistent state.». Això valida l'estat de dependències, **no** la integritat dels càlculs de totes les etapes.

## Ordre general (sense orquestrador únic)

1. **DAT-01/02:** adquisició, verificació de fonts i registres de procedència.
2. **DAT-03/04:** harmonització/denominadors i diagnòstic territorial.
3. **INT-01_01 a INT-01_05:** integració dels components.
4. **IND-01_01 i IND-01_02:** indicadors anuals, preus deflactats amb F017.
5. **ANA-01 a ANA-08**, excepte ANA-06 (decisió de no construir índex compost).
6. **ANA-09.1 a ANA-09.5** i **ANA-10.1 a ANA-10.2**, que no recalculen la PCA.
7. **VIS-01_01:** 20 figures del conjunt original; la figura addicional d'ANA-10.2 la crea el mateix `ANA-10_02`.

Aquest esquema no substitueix la revisió de les dependències de cada script. La reconstrucció integral continua pendent.

## Execució específica de les anàlisis complementàries

Requereix les dades originals i/o els intermedis propis de cada script. `ANA-09_01` utilitza F013; `ANA-09_02` utilitza F003, F001-DEN i F017; `ANA-09_03` necessita les dues sortides anteriors i els indicadors D6; `ANA-09_04` incorpora el contrast F003-ALT i la sensibilitat de F013; `ANA-09_05` contrasta cinc xifres nominals de l'informe municipal de 2021 amb la sortida d'ANA-09.2. `ANA-10_01` tracta els originals F008 i F009; `ANA-10_02` analitza la taula d'ANA-10.1 i en genera la figura anual.

Des de l'arrel del projecte, en una sessió R neta i **després de disposar de totes les entrades**:

```r
source("scripts/ANA-09_01_context_atur_F013.R", encoding = "UTF-8")
source("scripts/ANA-09_02_context_renda_F003.R", encoding = "UTF-8")
source("scripts/ANA-09_03_contrast_context_D6.R", encoding = "UTF-8")
source("scripts/ANA-09_04_validacio_F013_F003_ALT.R", encoding = "UTF-8")
source("scripts/ANA-09_05_contrast_publicacio_RDL_2021.R", encoding = "UTF-8")

source("scripts/ANA-10_01_pilot_mobilitat_educativa_F008.R", encoding = "UTF-8")
source("scripts/ANA-10_02_trajectoria_i_figura_F008.R", encoding = "UTF-8")
renv::status()
```

Els scripts poden rebutjar una sortida existent amb contingut diferent en comptes de sobreescriure-la. **No esborrar resultats consolidats per forçar-ne la regeneració**: abans cal investigar els motius de la discrepància.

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
- **F003:** l'agregació ponderada és una estimació derivada per barri; no equival als imports municipals publicats. Per al 2021, l'ANA-09.5 obté Barcelona **21.916,55 €** enfront de **21.642 €** publicats (+1,27 %), i diferències majors en alguns barris. F003 només arriba al 2023 i F003-ALT és un contrast de rangs, no una extensió equivalent de la sèrie.
- **F008:** tres categories completes de sis; els percentatges sobre les tres seleccionades no són proporcions sobre tots els moviments. El perfil universitaris/CFGS entre districtes passa del **46,81 %** (2015) al **53,30 %** (2025) sobre aquest denominador, amb trajectòria no monòtona. Els totals de F008 i F009 no acrediten el mateix univers estadístic.
- **Cartografia:** GEO002 no prova la invariància temporal dels límits; no interpretar els mapes sobre geometria comuna com a reconstruccions dels límits històrics.
- **Causalitat:** els resultats són descriptius; saldos interdistrictals nuls a ciutat no proven la completitud exhaustiva ni el caràcter voluntari dels moviments.

## Figures i coherència amb la memòria

`VIS-01_01_regeneracio_figures_estil_UOC.R` registra 20 figures. La imatge `ANA-10_02_perfil_educatiu_interdistrictal.png`, escrita també a `resultats/figures/VIS-01/`, **és una figura addicional generada per ANA-10.2**, amb format coherent amb VIS-01; no s'ha d'afegir manualment al CSV de registre regenerat per VIS-01_01.

La còpia per a TeXworks va a `figures/grafics/ANA-10_02_perfil_educatiu_interdistrictal.png` **dins del projecte LaTeX**, que és una carpeta independent del projecte R. Els recursos gràfics originals i el PDF final s'han de validar localment abans del lliurament del 15/12/2026.

## Git, fonts i llicències

Versionar scripts, les **11 taules CSV** d'ANA-09/10, la nova figura final i la documentació coherent. No cal versionar dades originals, RDS intermedis, còpies de seguretat de PNG, ZIP de treball, PDFs temporals ni els CSV de controls independents en Python si no es publica el procediment per regenerar-los. Les fonts originals s'identifiquen per inventari i registres MD5; cal respectar les seves condicions de reutilització.

Per a la selecció de fitxers i la revisió de l'staging, vegeu `documentacio/GUIA_Git_tancament_M3_2026-12-14.md`.

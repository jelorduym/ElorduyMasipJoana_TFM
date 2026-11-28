# F011 - Notes del control de qualitat (DAT-02.2)

## Font i unitats
- Font: Generalitat de Catalunya / INCASOL. Mercat de lloguer a Barcelona per districtes i barris.
- Quatre XLSX originals conservats a `dades/originals/F011/`: contractes, lloguer mensual, lloguer per m2 i superficie mitjana.
- Cobertura TFM: 2015-2025, 11 anualitats; cada font conte Barcelona, 10 districtes i 73 barris anualment.
- Unitats: nombre de contractes; EUR/mes; EUR/m2/mes; m2.
- Els quatre MD5 originals es comproven contra `metadades/registre_procedencia_F011.csv`.
- Els dos XLSX de lloguer tenen la capcalera d'anys a la fila 5; els de contractes i superficie, a la fila 4.

## Integritat i valors no disponibles (2015-2025)
- Graella completa: 3696 cel.les = 4 variables x (73 barris + 10 districtes + ciutat) x 11 anys.
- Valors numerics: 3676. Valors no disponibles: 20 (19 textos `nd` i 1 text `n.d.`).
- Les 20 no disponibilitats son exclusivament de barri; cap manca en districtes o ciutat.
- Per variable als 73 barris: contractes 803 numerics/0 absents; lloguer mensual 794/9 `nd`; lloguer per m2 793/10 `nd`; superficie 802/1 `n.d.`.
- Sense buits, altres simbols, zeros, negatius, claus duplicades ni variants dels noms territorials entre fitxers.
- Dels 20 valors no disponibles, 18 tenen menys de sis contractes i dos en tenen sis.
- Excepcio: Can Peguera, 2020, codi 47: lloguer per m2 = `nd` i superficie = `n.d.`, amb sis contractes; el lloguer mensual si es numeric.
- La relacio entre la disponibilitat i el nombre de contractes es descriptiva: el llindar <6 no explica per si sol totes les absencies. La causa de les dues excepcions queda pendent de confirmar.
- Els textos `nd` i `n.d.` es conserven com a categories diferenciades; no s'han convertit en zero ni imputat.

## Diferencies territorials del nombre de contractes
- El 2015, ciutat = 40623 contractes i districtes = 40623, pero barris = 38038 (diferencia ciutat-barris = 2585).
- Entre 2016 i 2025, les sumes dels 10 districtes i dels 73 barris coincideixen, pero queden per sota del total de ciutat.
- El total de ciutat no s'ha substituit per la suma de barris o districtes; el motiu de les diferencies i la geolocalitzacio s'han de revisar amb les metadades de la font.
- Els valors mitjans de lloguer mensual, lloguer per m2 i superficie NO es poden agregar sumant barris o districtes.

| Any | Ciutat | Suma districtes | Suma barris | Ciutat - districtes | Ciutat - barris |
|---|---:|---:|---:|---:|---:|
| 2015 | 40623 | 40623 | 38038 | 0 | 2585 |
| 2016 | 42182 | 40628 | 40628 | 1554 | 1554 |
| 2017 | 49953 | 47326 | 47326 | 2627 | 2627 |
| 2018 | 53524 | 51981 | 51981 | 1543 | 1543 |
| 2019 | 51294 | 49789 | 49789 | 1505 | 1505 |
| 2020 | 40416 | 39112 | 39112 | 1304 | 1304 |
| 2021 | 57158 | 54700 | 54700 | 2458 | 2458 |
| 2022 | 47927 | 46692 | 46692 | 1235 | 1235 |
| 2023 | 38683 | 36571 | 36571 | 2112 | 2112 |
| 2024 | 32903 | 31119 | 31119 | 1784 | 1784 |
| 2025 | 30789 | 30635 | 30635 | 154 | 154 |

## Relacio de tots els valors no disponibles als barris
| Variable | Any | Codi barri | Barri | Text original | Contractes |
|---|---:|---:|---|---|---:|
| lloguer_mensual | 2017 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 4 |
| lloguer_m2 | 2017 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 4 |
| lloguer_mensual | 2018 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 3 |
| lloguer_m2 | 2018 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 3 |
| lloguer_mensual | 2020 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 5 |
| lloguer_m2 | 2020 | 12 | la Marina del Prat Vermell - AEI Zona Franca | nd | 5 |
| lloguer_m2 | 2020 | 47 | Can Peguera | nd | 6 |
| superficie | 2020 | 47 | Can Peguera | n.d. | 6 |
| lloguer_mensual | 2021 | 47 | Can Peguera | nd | 5 |
| lloguer_m2 | 2021 | 47 | Can Peguera | nd | 5 |
| lloguer_mensual | 2022 | 42 | la Clota | nd | 5 |
| lloguer_mensual | 2022 | 47 | Can Peguera | nd | 5 |
| lloguer_m2 | 2022 | 42 | la Clota | nd | 5 |
| lloguer_m2 | 2022 | 47 | Can Peguera | nd | 5 |
| lloguer_mensual | 2023 | 47 | Can Peguera | nd | 2 |
| lloguer_mensual | 2023 | 56 | Vallbona | nd | 5 |
| lloguer_m2 | 2023 | 47 | Can Peguera | nd | 2 |
| lloguer_m2 | 2023 | 56 | Vallbona | nd | 5 |
| lloguer_mensual | 2024 | 56 | Vallbona | nd | 4 |
| lloguer_m2 | 2024 | 56 | Vallbona | nd | 4 |

## Limitacions i decisions pendents
- Els preus de lloguer contractual son mitjanes dels contractes registrats, no el preu de tot el parc d'habitatges ni el pagat per totes les llars.
- La comparabilitat temporal, la representativitat territorial i les diferencies de geolocalitzacio s'han de revisar a DAT-04.
- A DAT-03 cal decidir el tractament de les 20 no disponibilitats sense imputar automaticament els valors.
- A IND-01 cal prioritzar, amb justificacio, el lloguer per m2 com a possible indicador principal, conservar els preus nominals i valorar l'ajust per inflacio amb F017.
- No es poden atribuir els canvis del lloguer exclusivament a gentrificacio sense contrast amb altres dimensions.

## Fitxers de seguiment
- `metadades/control_qualitat_F011.csv`: 132 registres, per variable x ambit x any.
- `metadades/disponibilitat_categories_F011.csv`: 12 registres, per variable x ambit.
- `metadades/registre_procedencia_F011.csv`: procedencia i MD5 dels 4 originals (no modificat).
- Els originals no es modifiquen. L'execucio repetida no sobreescriu metadades diferents.

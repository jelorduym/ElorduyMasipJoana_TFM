# F012 - Notes del control de qualitat (DAT-02.2)

## Font, cobertura i fulls anuals
- Font: Generalitat de Catalunya. Estadistica de les compravendes d'habitatges registrades i el preu de venda a Barcelona.
- 11 originals a `dades/originals/F012/`: 4 XLS i 7 XLSX, anualitats 2015-2025.
- Fulls anuals: `4t15_acum` a `4t24_acum` i full `2025` en l'Excel de 2025.
- Periode del full verificat: `Any 2015` a `Any 2023`, `Gener - desembre 2024`, `gener 2025 -desembre 2025`.
- Cada any conte ciutat (1), 10 districtes i 73 barris, amb les 14 variables analitzades.
- Els 11 MD5 originals coincideixen amb `metadades/registre_procedencia_F012.csv`.
- La validacio de la capcalera comprova E=`Habitatge usat`, F=`Total` i R=`Habitatge usat` als 11 fulls.

## Integritat, valors no disponibles i zeros
- 12936 cel.les territorials-any-variable (11 x 84 x 14): 12908 numeriques i 28 `n.d.`.
- Les 28 `n.d.` es concentren exclusivament en barris de 2025 i variables de preu; no hi ha `nd`, `..`, guions, buits ni altres simbols.
- Els 28 casos provenen de sis combinacions de variable amb no disponibilitat: 11 en preu total nou, 11 en preu per m2 nou, 1 en preu total general, 1 en preu per m2 general, 2 en preu total usat i 2 en preu per m2 usat.
- Zeros numerics originals en totes les variables: 2384. Els zeros NO es recodifiquen automaticament a `NA` ni s'imputen.
- Entre els zeros, 18 corresponen al preu per m2 de l'habitatge usat a escala de barri. En 15 d'aquests casos hi ha una o mes compravendes d'habitatge usat, i en 6 hi ha almenys sis operacions.
- Un preu per m2 igual a zero amb compravendes positives no es pot interpretar com un preu real de zero euros sense validacio metodologica.
- No hi ha claus any-ambit-codi-variable duplicades ni discrepancies en la identitat compravendes nou lliure + nou protegit + usat = total.

## Disponibilitat de preus per variable i ambit (2015-2025)
| Variable | Ambit | Numerics | n.d. | Zeros numerics |
|---|---|---:|---:|---:|
| preu_total_nou | barri | 792 | 11 | 292 |
| preu_total_usat | barri | 801 | 2 | 18 |
| preu_total_total | barri | 802 | 1 | 14 |
| preu_m2_nou | barri | 792 | 11 | 291 |
| preu_m2_usat | barri | 801 | 2 | 18 |
| preu_m2_total | barri | 802 | 1 | 14 |

## Diferencies entre totals territorials de compravendes
- Les sumes de districtes i de barris coincideixen entre si cada any, pero son inferiors al total publicat per a la ciutat.
- El 2015 la diferencia entre ciutat i suma de barris es 223 operacions; el 2025 es 91 operacions.
- La discrepancia territorial es compatible amb l'existencia d'operacions no assignades territorialment, pero no se'n confirma aqui la causa per a cada any.
- Els recomptes d'operacions es poden sumar per descriure cobertura; no se sumen mitjanes de preu ni de superficie.

| Any | Ciutat | Suma districtes | Suma barris | Ciutat - districtes | Ciutat - barris |
|---|---:|---:|---:|---:|---:|
| 2015 | 12229 | 12006 | 12006 | 223 | 223 |
| 2016 | 14266 | 14077 | 14077 | 189 | 189 |
| 2017 | 15676 | 15559 | 15559 | 117 | 117 |
| 2018 | 13791 | 13655 | 13655 | 136 | 136 |
| 2019 | 13409 | 13313 | 13313 | 96 | 96 |
| 2020 | 9861 | 9777 | 9777 | 84 | 84 |
| 2021 | 13803 | 13686 | 13686 | 117 | 117 |
| 2022 | 16029 | 15885 | 15885 | 144 | 144 |
| 2023 | 14899 | 14774 | 14774 | 125 | 125 |
| 2024 | 15800 | 15691 | 15691 | 109 | 109 |
| 2025 | 15960 | 15869 | 15869 | 91 | 91 |

## Relacio dels 28 valors no disponibles (2025)
| Any | Codi barri | Barri | Variable | Valor | C. usat | C. nou lliure | C. nou protegit |
|---|---:|---|---|---|---:|---:|---:|
| 2025 | 11 | el Poble Sec | preu_total_nou | n.d. | 490 | 2 | 0 |
| 2025 | 11 | el Poble Sec | preu_m2_nou | n.d. | 490 | 2 | 0 |
| 2025 | 21 | Pedralbes | preu_total_nou | n.d. | 117 | 2 | 0 |
| 2025 | 21 | Pedralbes | preu_m2_nou | n.d. | 117 | 2 | 0 |
| 2025 | 22 | Vallvidrera, el Tibidabo i les Planes | preu_total_nou | n.d. | 39 | 1 | 0 |
| 2025 | 22 | Vallvidrera, el Tibidabo i les Planes | preu_m2_nou | n.d. | 39 | 1 | 0 |
| 2025 | 32 | el Camp d'en Grassot i Gràcia Nova | preu_total_nou | n.d. | 284 | 1 | 0 |
| 2025 | 32 | el Camp d'en Grassot i Gràcia Nova | preu_m2_nou | n.d. | 284 | 1 | 0 |
| 2025 | 33 | el Baix Guinardó | preu_total_nou | n.d. | 207 | 1 | 0 |
| 2025 | 33 | el Baix Guinardó | preu_m2_nou | n.d. | 207 | 1 | 0 |
| 2025 | 42 | la Clota | preu_total_usat | n.d. | 1 | 13 | 0 |
| 2025 | 42 | la Clota | preu_m2_usat | n.d. | 1 | 13 | 0 |
| 2025 | 45 | Porta | preu_total_nou | n.d. | 192 | 1 | 0 |
| 2025 | 45 | Porta | preu_m2_nou | n.d. | 192 | 1 | 0 |
| 2025 | 47 | Can Peguera | preu_total_usat | n.d. | 1 | 0 | 0 |
| 2025 | 47 | Can Peguera | preu_total_total | n.d. | 1 | 0 | 0 |
| 2025 | 47 | Can Peguera | preu_m2_usat | n.d. | 1 | 0 | 0 |
| 2025 | 47 | Can Peguera | preu_m2_total | n.d. | 1 | 0 | 0 |
| 2025 | 50 | les Roquetes | preu_total_nou | n.d. | 234 | 1 | 0 |
| 2025 | 50 | les Roquetes | preu_m2_nou | n.d. | 234 | 1 | 0 |
| 2025 | 51 | Verdun | preu_total_nou | n.d. | 158 | 1 | 0 |
| 2025 | 51 | Verdun | preu_m2_nou | n.d. | 158 | 1 | 0 |
| 2025 | 55 | Ciutat Meridiana | preu_total_nou | n.d. | 198 | 1 | 0 |
| 2025 | 55 | Ciutat Meridiana | preu_m2_nou | n.d. | 198 | 1 | 0 |
| 2025 | 63 | Navas | preu_total_nou | n.d. | 142 | 2 | 0 |
| 2025 | 63 | Navas | preu_m2_nou | n.d. | 142 | 2 | 0 |
| 2025 | 73 | la Verneda i la Pau | preu_total_nou | n.d. | 324 | 2 | 0 |
| 2025 | 73 | la Verneda i la Pau | preu_m2_nou | n.d. | 324 | 2 | 0 |

## Relacio dels 18 zeros al preu per m2 de l'habitatge usat
| Any | Codi barri | Barri | Compravendes usat | Preu per m2 publicat |
|---|---:|---|---:|---:|
| 2015 | 12 | la Marina del Prat Vermell - Zona Franca | 2 | 0 |
| 2015 | 54 | Torre Baró | 0 | 0 |
| 2016 | 42 | la Clota | 0 | 0 |
| 2017 | 42 | la Clota | 1 | 0 |
| 2019 | 47 | Can Peguera | 8 | 0 |
| 2020 | 42 | la Clota | 0 | 0 |
| 2021 | 42 | la Clota | 2 | 0 |
| 2021 | 56 | Vallbona | 4 | 0 |
| 2021 | 58 | Baró de Viver | 19 | 0 |
| 2022 | 42 | la Clota | 2 | 0 |
| 2022 | 56 | Vallbona | 2 | 0 |
| 2022 | 58 | Baró de Viver | 20 | 0 |
| 2023 | 42 | la Clota | 1 | 0 |
| 2023 | 58 | Baró de Viver | 25 | 0 |
| 2024 | 42 | la Clota | 2 | 0 |
| 2024 | 56 | Vallbona | 2 | 0 |
| 2024 | 58 | Baró de Viver | 29 | 0 |
| 2025 | 58 | Baró de Viver | 23 | 0 |

## Limitacions i decisions pendents
- DAT-03: separar els zeros de preu potencialment no interpretables dels zeros de recomptes; definir criteris de disponibilitat sense tractar els `n.d.` com a zeros.
- DAT-04: verificar comparabilitat temporal dels 14 indicadors i estabilitat territorial dels barris; revisar les diferencies per geolocalitzacio.
- IND-01: prioritzar provisionalment el preu de l'habitatge usat per m2 construit i valorar l'ajust per inflacio mitjancant F017, mantenint valors nominals i reals separats.
- No deduir desplacament involuntari ni gentrificacio a partir de preus i compravendes sense contrast amb les altres dimensions.
- La llicencia de reutilitzacio d'aquests fitxers queda pendent de verificacio documental.

## Fitxers de seguiment
- `metadades/control_qualitat_F012.csv`: 462 files (14 variables x 3 ambits x 11 anys).
- `metadades/disponibilitat_categories_F012.csv`: 42 files (14 variables x 3 ambits).
- `metadades/registre_procedencia_F012.csv`: URL i MD5 dels 11 originals, sense modificacions.
- Els originals i el registre no es modifiquen; l'execucio repetida no sobreescriu documentacio diferent.

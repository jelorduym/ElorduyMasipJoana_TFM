# Control de qualitat - F004-ALT

Font: Open Data BCN. Període: 2015-2025.
Població per continent de naixement, edat quinquennal i sexe, a escala de barri.

## Codis de continent de naixement (diccionari oficial)

- 1: Àfrica.
- 2: Amèrica.
- 3: Àsia.
- 4: Europa (inclou Espanya).
- 5: Oceania.
- 999: No consta.
- SEXE: 1 = dona; 2 = home.
- EDAT_Q: 0-20 = grups quinquennals; 21 = No consta.

## Diagnòstic de qualitat

- 123651 registres publicats; 30469 valors protegits (..).
- 78708 combinacions absents de la graella 73 barris x 2 sexes x 21 edats x 6 continents x 11 anys.
- Tres registres d'EDAT_Q=21 (2016, 2017 i 2018), protegits i exclosos de la graella habitual.
- Sense claus duplicades, valors buits ni altres codis de valor no numèrics.
- La categoria 999 (No consta) concentra 30442 combinacions absents.
- La categoria 4 (Europa, inclosa Espanya) té 889 valors protegits.
- La categoria 5 (Oceania) té 28556 combinacions absents i 4823 valors protegits.
- Els valors protegits i les combinacions absents no equivalen a zero.
- No s'han reconstruït cel·les protegides ni imputat dades.
- Europa inclou Espanya: no es pot interpretar directament com a Europa estrangera.
- La comparabilitat de les geometries territorials i de les categories es revisarà a DAT-04.
- Verificar la viabilitat dels numeradors per grup d'edat i sexe abans d'IND-01.

## Resultats reproduïbles

- metadades/control_qualitat_F004-ALT.csv
- metadades/disponibilitat_categories_F004-ALT.csv
- metadades/registre_procedencia_F004-ALT.csv

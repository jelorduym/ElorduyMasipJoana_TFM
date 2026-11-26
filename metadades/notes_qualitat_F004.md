# Control de qualitat - F004

Font: Open Data BCN. Període: 2015-2025.
Població per lloc de naixement, edat quinquennal i sexe, a escala de barri.

## Codis de lloc de naixement (diccionari oficial)

- 1: Barcelona ciutat.
- 2: Resta de Catalunya.
- 3: Resta d'Espanya.
- 4: Resta de la Unió Europea.
- 5: Resta del món.
- 6: No consta.
- SEXE: 1 = dona; 2 = home.
- EDAT_Q: 0-20 = grups quinquennals; 21 = No consta.

## Diagnòstic de qualitat

- 159237 registres publicats; 24176 valors protegits (..).
- 43122 combinacions absents de la graella 73 barris x 2 sexes x 21 edats x 6 llocs x 11 anys.
- Tres registres d'EDAT_Q=21 (2016, 2017 i 2018), exclosos de la graella habitual.
- Sense claus duplicades, valors buits ni altres codis de valor no numèrics.
- La categoria 6 (No consta) concentra 30442 combinacions absents.
- La categoria 4 (Resta de la Unió Europea) té 8355 valors protegits.
- Els valors protegits i les combinacions absents no equivalen a zero.
- No s'han reconstruït cel·les protegides ni imputat dades.
- Verificar la comparabilitat temporal de Resta de la Unió Europea (composició de la UE).
- Verificar la viabilitat dels numeradors per grup d'edat i sexe abans d'IND-01.
- La comparabilitat de les geometries territorials correspon a DAT-04.

## Resultats reproduïbles

- metadades/control_qualitat_F004.csv
- metadades/disponibilitat_categories_F004.csv
- metadades/registre_procedencia_F004.csv

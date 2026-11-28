# Control de qualitat - F005-ALT

Font: Open Data BCN. Període: 2015-2025.
Domicilis per nombre de persones, secció censal, AEB, barri i districte.

## Codis N_PERSONES_AGG (diccionari oficial)

- 1: Una persona.
- 2: Dues persones.
- 3: Tres persones.
- 4: Quatre persones.
- 5: Cinc persones.
- 6: Sis persones.
- 7: Set persones.
- 8: Vuit persones.
- 9: Nou o més persones (categoria oberta; no equival a nou exactament).

## Diagnòstic de qualitat

- 101875 registres publicats en 11 anualitats.
- 1068 seccions censals, 233 AEB, 73 barris i 10 districtes observats cada any.
- Sense valors protegits (..), zeros publicats, buits ni claus duplicades.
- 3857 combinacions absents de la graella 1068 seccions x 9 categories x 11 anys.
- Categories 1-5: cap combinació absent en la graella observada.
- Categories 6-9: absències respectives de 16, 428, 1878 i 1535 combinacions.
- Absència de registre no equival necessàriament a zero; no s'imputen absències.
- Seccions multibarri dins de cada anualitat: 0 segons la clau districte + secció.
- La constància dels recomptes territorials no acredita l'estabilitat de les delimitacions; revisar-ho a DAT-04.
- La variable Valor compta domicilis, no persones; verificar denominadors abans d'IND-01.
- La categoria 9 agrupa nou persones o més: no es pot obtenir una mitjana exacta de la mida de domicili assumint que equival a nou.
- Comparar amb F005 abans de construir indicadors compostos o sumar distribucions de fonts diferents.
- Els originals i el registre de procedència no s'han modificat.

## Resultats reproduïbles

- metadades/control_qualitat_F005-ALT.csv
- metadades/disponibilitat_categories_F005-ALT.csv
- metadades/registre_procedencia_F005-ALT.csv

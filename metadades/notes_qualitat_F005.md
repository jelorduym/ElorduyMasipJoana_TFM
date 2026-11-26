# Control de qualitat - F005

Font: Open Data BCN. Període: 2015-2025.
Domicilis per estructura del domicili, secció censal, AEB, barri i districte.

## Codis TIPUS_DOMICILI (diccionari oficial)

- 1: Una dona de 18 a 64 anys.
- 2: Un home de 18 a 64 anys.
- 3: Una dona de 65 anys i més.
- 4: Un home de 65 anys i més.
- 5: Dues persones de 18 a 64 anys.
- 6: Dues persones de 65 anys i més.
- 7: Dues persones: una de 18-64 anys i l'altra de 65 i més.
- 8: Dues persones o més totes majors de 18 anys.
- 9: Dues persones o més: una dona de 18 anys i més amb altres menors de 18 anys.
- 10: Dues persones o més: un home de 18 anys i més amb altres menors de 18 anys.
- 11: Tres persones o més: dues de 18 anys i més i la resta menors de 18 anys.
- 12: Altres domicilis amb una o més persones menors de 18 anys.

## Diagnòstic de qualitat

- 140164 registres publicats en 11 anualitats.
- 1068 seccions censals, 233 AEB, 73 barris i 10 districtes observats cada any.
- Sense valors protegits (..), zeros publicats, buits ni claus duplicades.
- 812 combinacions absents de la graella 1068 seccions x 12 tipus x 11 anys.
- Totes les absències corresponen al codi 10; 2015 en té 77 i 2025 en té 59.
- Absència de registre no equival necessàriament a zero; no s'imputen absències.
- El codi 8 pot solapar-se literalment amb els codis 5-7: verificar l'exclusivitat de les categories abans de sumar-les.
- Seccions multibarri dins de cada anualitat: 0 segons la clau districte + secció.
- La constància dels recomptes territorials no acredita l'estabilitat de les delimitacions; revisar-ho a DAT-04.
- Un domicili no és una persona; verificar denominadors i interpretació abans d'IND-01.
- Els originals i el registre de procedència no s'han modificat.

## Resultats reproduïbles

- metadades/control_qualitat_F005.csv
- metadades/disponibilitat_categories_F005.csv
- metadades/registre_procedencia_F005.csv

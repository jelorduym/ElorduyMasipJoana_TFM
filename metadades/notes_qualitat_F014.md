# F014 - Notes del control de qualitat (DAT-02.2)

## Procedència i estructura
- Font: Ajuntament de Barcelona, Portal Barcelona Dades.
- Tres ZIP originals: HUT, places en HUT i establiments per categoria.
- Cada ZIP inclou `Metadata.txt` i `Taula estadistica.csv`.
- CSV: separador `;`, codificació Windows-1252; unitat `Nombre`.
- MD5 contrastats amb el registre: 3 ZIP i 6 fitxers interns.
- Els originals es conserven sense modificacions.

## Cobertura
- HUT: 2014-2025; per al TFM, 2015-2025.
- Places en HUT i establiments per categoria: 2017-2025.
- Referència temporal: 31 de desembre de cada any.
- Cada sèrie conté 76 territoris: Barcelona, 10 districtes i 65 barris.
- No apareixen els 73 barris a l'exportació; els CSV no aporten codis territorials.
- La tercera taula conté 407 files i 17 categories d'allotjament.

## Disponibilitat i limitacions
- Total de guions a les tres sèries: 1995.
- El símbol `-` es manté diferenciat: no s'interpreta automàticament com a zero.
- Places en HUT: els 65 barris presenten `-` el 2017, 2018 i 2019.
- A la taula per categoria canvia marcadament la disponibilitat el 2023; no s'infereix un canvi real en l'activitat turística.
- Cal verificar en una fase posterior la interpretació dels guions, els 8 barris absents i la comparabilitat temporal.
- Cal revisar posteriorment la coherència dels totals entre ciutat, districtes i barris.
- No s'han comparat ni harmonitzat les tres sèries en aquesta fase.

## Fitxers de seguiment
- `metadades/control_qualitat_F014.csv`: 90 files (sèrie-any-àmbit).
- `metadades/disponibilitat_categories_F014.csv`: 9 files (sèrie-àmbit).
- `metadades/registre_procedencia_F014.csv`: registre anterior al control, no modificat.

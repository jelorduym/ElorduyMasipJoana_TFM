# Control de qualitat - F004-INE

Font: INE, taula 66386 - Poblacio per sexe i pais de naixement (principals paisos).
Original: dades/originals/F004-INE/66386.csv (CSV complet d'Espanya).
Anys observats a l'original: 2021, 2022, 2023, 2024, 2025, 2026.
Periode d'analisi 2021-2025 disponible: TRUE.
Anualitats addicionals fora del TFM: 2026.
Codificacio de lectura: UTF-8.

## Cobertura territorial

- 2021: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- 2022: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- 2023: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- 2024: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- 2025: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- 2026: 250.614 registres totals; 67.347 de Barcelona; 1068 etiquetes de seccio de Barcelona; 0 claus duplicades de Barcelona.
- Etiquetes de municipi identificades com a Barcelona: 08019 Barcelona
- Les etiquetes de seccio s'han comptat sense assumir la correspondencia geomètrica entre anys.
- Les files agregades de seccio no s'han assimilat a seccions censals individuals.

## Integritat i valors

- El MD5 coincideix amb el registre de procedencia (1 original).
- Els valors s'han classificat com a numerics, '..', guio, buits o altres simbols.
- Els buits territorials en files agregades no impliquen necessariament errors.
- Les claus duplicades es comproven dins de Barcelona a partir de totes les dimensions del CSV.
- L'original no s'ha modificat ni filtrat; els resums son documentacio de qualitat.

## Comparabilitat i decisions pendents
- El 2026 es conserva a l'original i al control, pero queda fora del periode d'analisi del TFM.
- Hi ha 63 registres anuals amb algun camp essencial buit al total estatal i cap a Barcelona; cal interpretar-los segons el nivell d'agregacio.
- Els valors buits del camp Total es concentren fora de Barcelona en les dades observades.

- La font correspon al cens anual de poblacio; no s'uneix automaticament a series padronals.
- La taula publica paisos de naixement seleccionats i agrupacions: no es pressuposa exhaustivitat per pais.
- Cal verificar l'encaix temporal i territorial amb la resta de fonts i la cartografia.
- Cal revisar el significat dels zeros i dels valors absents/suprimits, si se'n detecten.
- L'agregacio de seccions censals a barris correspon a una fase posterior (DAT-04).
- No es construeixen indicadors, no s'imputen valors i no es comparen categories amb altres fonts.

## Fitxers reproduibles

- metadades/registre_procedencia_F004-INE.csv
- metadades/control_qualitat_F004-INE.csv
- metadades/categories_F004-INE.csv

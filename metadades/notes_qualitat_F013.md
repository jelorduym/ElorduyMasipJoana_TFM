# F013 - Notes del control de qualitat (DAT-02.2)

## Font i procedencia
- Font: Ajuntament de Barcelona, Portal Barcelona Dades, 'Pes de l'atur'.
- URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/av935yrhx9
- Original: `dades/originals/F013/Taula estadistica - Pes de l’atur.zip`.
- El ZIP conté `Taula estadistica.csv` i `Metadata.txt`; llicencia indicada a les metadades: CC BY 4.0.
- CSV separat per punt i coma, decimal amb coma i text codificat en Windows-1252.
- Unitat a `Metadata.txt`: `Taxa`. L'indicador es 'pes de l'atur'; no s'ha d'equiparar a la taxa d'atur EPA.
- La integritat del ZIP, el CSV i `Metadata.txt` es verifica mitjancant tres MD5 contrastats amb `metadades/registre_procedencia_F013.csv`.

## Cobertura i estructura
- L'exportacio conte 178 mesos entre gener de 2012 i octubre de 2026; s'analitza exclusivament 2015-2025.
- Periode del TFM: 132 mesos (12 per any, 2015-2025), tots presents.
- Cada mes te 84 territoris: Barcelona (ciutat), 10 districtes i 73 barris.
- Total de 11088 cel.les territori-mes (132 x 84), totes numeriques i sense duplicats.
- La taula original publica els noms territorials, sense codis oficials de barri ni de districte.
- Les capcaleres originals corresponen a dates mensuals (per exemple, 31 Gen. 2012); no s'interpreten com a mitjanes anuals.

## Qualitat i disponibilitat dels valors
- Valors numerics: 11088 de 11088 (100 %).
- Valors `..`, `-`, `nd`, `n.d.`, buits o altres simbols: 0.
- Zeros: 0; negatius: 0; valors fora de l'interval 0-100: 0.
- No hi ha mesos amb menys de 84 territoris, claus territori-any-mes duplicades ni noms territorials duplicats.
- Rang de valors a ciutat: 5,30-9,64; districtes: 3,06-13,46; barris: 2,30-21,15.
- El control comprova les variables tal com s'han exportat: no s'han corregit, imputat ni agregat valors.

## Comparabilitat territorial i temporal
- La denominacio 'Sant Andreu (Districte)' es diferencia de 'Sant Andreu (Barri)' a l'original.
- DAT-04: verificar la correspondencia exacta de cada nom amb els codis oficials, sense correspondencies aproximades ni assignacions automatiques.
- DAT-04: comprovar definicions, denominador, canvis metodologics i comparabilitat temporal de l'indicador abans de construir series definitives.
- IND-01: decidir i justificar l'agregacio temporal dels dotze valors mensuals per any (mitjana anual, mes de referencia o altra), mantenint la serie mensual original.
- L'indicador descriu atur registrat, no acredita per si sol processos de gentrificacio o desplacament involuntari.

## Fitxers de seguiment
- `metadades/control_qualitat_F013.csv`: 33 files (11 anys x 3 ambits territorials).
- `metadades/disponibilitat_categories_F013.csv`: 3 files (1 indicador x 3 ambits territorials).
- `metadades/registre_procedencia_F013.csv`: registre previ, sense modificacions.
- L'script no sobreescriu documentacio preexistent que difereixi del resultat nou.

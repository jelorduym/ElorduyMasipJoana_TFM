# F013-ALT - Notes del control de qualitat (DAT-02.2)

## Font, procedencia i format
- Font: Ajuntament de Barcelona, Portal Barcelona Dades, 'Nombre de persones registrades a l'atur per sexe'.
- URL: https://portaldades.ajuntament.barcelona.cat/ca/estadistiques/f4zfy4mdvl
- Original: `dades/originals/F013-ALT/Taula estadistica - Nombre de persones registrades a l'atur per sexe.zip` (conservat sense modificacions).
- ZIP: `Taula estadistica.csv` i `Metadata.txt`; llicencia CC BY 4.0 segons les metadades originals.
- Data de publicacio de l'exportacio: 2026-11-29T10:40:38Z (segons `Metadata.txt` de l'original revisat).
- CSV: separador `;`, decimals amb coma, codificacio Windows-1252.
- La unitat publicada es `Nombre`. No es converteix en taxa ni s'assumeix que tots els valors siguin nombres enters de persones.
- Integritat verificada: MD5 del ZIP, del CSV intern i de `Metadata.txt` contrastats amb `metadades/registre_procedencia_F013-ALT.csv` (3/3).

## Cobertura i territoris
- L'exportacio abasta gener de 2014 - octubre de 2026 (154 mesos); l'analisi usa nomes 2015-2025.
- Periode del TFM: 132 mensualitats completes (12 per any).
- Cada mes conte 86 categories territorials x 2 sexes = 172 cel.les: ciutat (1), districtes (10), barris (73) i especials (2).
- Categories de sexe: `Dona` i `Home`, sense altres categories a l'exportacio.
- Categories especials: `No consta (Districte)` i `No consta (Barri)`; no assignar-les a un barri o districte concret.
- El CSV publica noms territorials, no codis oficials; distingeix `Sant Andreu (Districte)` i `Sant Andreu (Barri)`.
- Total potencial i observat: 22704 cel.les territori-sexe-mes; cap mes incomplet ni clau duplicada.

## Disponibilitat i representacio numerica
- Valors numerics: 22512; simbol `-`: 192; `..`, `nd`, `n.d.`, buits o altres: 0.
- Dels 22512 valors numerics, 21120 tenen part decimal no nul.la; no s'arrodoneixen ni s'imputen.
- Cap valor numeric igual a zero o negatiu en el periode 2015-2025.
- Els 192 guions se situen exclusivament a `No consta (Districte)` entre 2015 i 2022: 24 per any (12 mesos x 2 sexes).
- De 2023 a 2025, `No consta (Districte)` conte valors numerics publicats; el canvi de disponibilitat requereix revisio metodologica.
- `No consta (Barri)` conte valors numerics en tot el periode, inclosos els anys amb guions en l'altra categoria especial.
- El significat oficial del simbol `-` no s'ha determinat amb aquestes comprovacions; conservar-lo diferenciat i no convertir-lo a zero.
- El significat dels decimals en una variable publicada com a `Nombre` continua pendent de confirmacio oficial.

## Criteris per a les fases posteriors
- DAT-03: conservar separadament els guions i els valors numerics; no fer imputacions ni arrodoniments automatics.
- DAT-04: verificar correspondencia exacta dels noms de territori amb els codis oficials, estabilitat temporal i tractament de `No consta`.
- DAT-04: confirmar la definicio de la variable, la representacio decimal i el canvi de disponibilitat dels guions abans d'harmonitzar.
- IND-01: si es resumeix anualment, justificar l'agregacio temporal sense confondre nivells de recompte amb taxes ni sumar mesos com si fossin persones diferents.
- F013-ALT aporta desagregacio per sexe; no s'equipara directament al 'pes de l'atur' de F013, que es una mesura relativa.
- La font es contextual i no identifica per si sola processos de gentrificacio o desplacament involuntari.

## Fitxers de seguiment
- `metadades/control_qualitat_F013-ALT.csv`: 88 files (11 anys x 4 ambits x 2 sexes).
- `metadades/disponibilitat_categories_F013-ALT.csv`: 8 files (4 ambits x 2 sexes).
- `metadades/registre_procedencia_F013-ALT.csv`: registre de procedencia anterior, sense modificacions.
- L'script no sobreescriu fitxers de documentacio preexistents amb contingut diferent.

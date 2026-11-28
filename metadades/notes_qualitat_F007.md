# F007 - Notes del control de qualitat (DAT-02.2)

## Origen i abast
- Font: Ajuntament de Barcelona, Portal de Dades de Barcelona.
- Taula: Persones emigrants per titulació acadèmica, nacionalitat i sexe.
- Exportació manual: un ZIP amb `Taula estadistica.csv` i `Metadata.txt`.
- Exportació original: 1997-2025; estudi: 2015-2025.
- Unitat: nombre de persones. Territoris: Barcelona (total de ciutat) i 10 districtes.
- Dimensions: 6 titulacions, 2 sexes, 4 nacionalitats i 11 anys del TFM.
- CSV original: Latin-1, separador punt i coma, dues files de capçalera.
- Original ZIP i MD5 dels dos fitxers interns verificats en el registre de procedència.

## Integritat i disponibilitat (2015-2025)
- 5.808 cel·les de la graella 11 anys × 11 territoris × 6 titulacions × 2 sexes × 4 nacionalitats.
- Valors numèrics: 3.436; símbol `..`: 623; símbol `-`: 1.749.
- Zero valors numèrics publicats com a 0; zero buits i altres símbols; zero claus duplicades.
- No hi ha combinacions absents a la graella exportada: totes les cel·les existeixen.
- L'absència de xifra numèrica en una cel·la no equival a una combinació absent.
- Les categories 'No consta' de nacionalitat i titulació són categories explícites, diferents del símbol `-`.
- El símbol `-` és especialment freqüent a la nacionalitat 'No consta' i a la titulació 'Sense estudis'.

## Limitacions i decisions pendents
- El fitxer `Metadata.txt` no documenta el significat de `..` ni de `-`.
- Cal confirmar-ne la semàntica amb la documentació oficial del Portal de Dades; provisionalment es conserven diferenciats.
- No transformar `-` o `..` en zero ni imputar-los sense justificació.
- No sumar el total Barcelona i els deu districtes: són nivells territorials diferents.
- Comparabilitat temporal de les categories de nacionalitat, especialment UE, pendent de verificar.
- Escala mínima disponible en aquesta exportació: districte; no permet atribució directa als barris.
- Aquesta auditoria no valida encara la comparabilitat longitudinal ni defineix indicadors D5.
- Fonts, categories, cobertura i límits d'ús es revisaran a DAT-03, DAT-04 i IND-01.

## Fitxers de seguiment
- `metadades/control_qualitat_F007.csv`: disponibilitat i símbols per any.
- `metadades/disponibilitat_categories_F007.csv`: disponibilitat per nacionalitat, titulació i territori.
- `metadades/registre_procedencia_F007.csv`: original i empremtes de control.
- No s'han modificat els originals, no s'han imputat dades ni s'ha reescrit el registre de procedència.

# F008 - Notes del control de qualitat (DAT-02.2)

## Origen i abast
- Font: Ajuntament de Barcelona, Portal Barcelona Dades.
- Taula: Canvis de domicili per titulació acadèmica i districte de baixa i districte d'alta.
- URL: https://portaldades.ajuntament.barcelona.cat/ca/estad%C3%ADstiques/r0xu98ughy
- Exportació manual: un ZIP amb `Taula estadistica.csv` i `Metadata.txt`.
- Llicència indicada a `Metadata.txt`: CC BY 4.0.
- Exportació original: 1997-2025; estudi: 2015-2025.
- Unitat: nombre de canvis de domicili (segons la taula exportada).
- Dimensions: 10 districtes de baixa, 10 districtes d'alta, 6 titulacions i 11 anys del TFM.
- No hi ha desagregació per sexe ni escala de barri en aquesta exportació.
- CSV original: CP1252 (Windows-1252), separador `;` i dues files de capçalera.
- ZIP i MD5 dels dos fitxers interns verificats en el registre de procedència.

## Integritat i disponibilitat (2015-2025)
- Graella completa: 6.600 cel·les = 11 anys × 10 districtes de baixa × 10 districtes d'alta × 6 titulacions.
- Valors numèrics: 4.716; símbol `..`: 616; símbol `-`: 1.268.
- Zero valors numèrics publicats com a 0; zero buits; zero altres símbols; zero claus duplicades.
- Totes les combinacions de la graella existeixen; una cel·la amb `..` o `-` no és una combinació absent.
- Titulació 'Sense estudis': 304 valors numèrics, 544 `..` i 252 `-`.
- Titulació 'No consta': 32 valors numèrics, 52 `..` i 1.016 `-`.
- Les altres titulacions tenen disponibilitat numèrica molt més elevada.
- Parelles dins del mateix districte: 660 cel·les (549 numèrics; 14 `..`; 97 `-`).
- Parelles entre districtes: 5.940 cel·les (4.167 numèrics; 602 `..`; 1.171 `-`).
- El nombre de cel·les no és el nombre de persones o de moviments.

## Limitacions i decisions pendents
- `Metadata.txt` no defineix el significat oficial dels símbols `..` i `-`.
- Cal verificar-lo a la documentació oficial; de moment es conserven com a categories de valor diferents.
- No convertir `..` o `-` en zeros ni imputar valors sense justificació.
- 'No consta' és una categoria explícita de titulació, diferent del símbol `-`.
- Els moviments dins del mateix districte (diagonal origen-destinació) s'han de separar dels fluxos entre districtes.
- La unitat de recompte de F008 no és directament equiparable als fluxos migratoris de F006 i F007.
- Cal revisar possibles canvis de codificació al llarg del temps; l'any 2015 presenta una distribució de símbols diferent.
- Només es disposa de districtes com a origen i destinació: no atribuir directament moviments als barris.
- L'auditoria inicial no acredita encara comparabilitat longitudinal ni defineix indicadors D5.
- Tractament de valors, comparabilitat temporal/territorial i indicadors: DAT-03, DAT-04 i IND-01.

## Fitxers de seguiment
- `metadades/control_qualitat_F008.csv`: recompte de tipus de valor per any.
- `metadades/disponibilitat_categories_F008.csv`: recompte per titulació, districtes d'origen/destinació i tipus de moviment.
- `metadades/registre_procedencia_F008.csv`: ZIP i empremtes MD5 dels fitxers interns.
- No s'han modificat originals ni registre de procedència, i no s'han imputat dades.

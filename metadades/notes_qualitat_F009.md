# F009 - Notes del control de qualitat (DAT-02.2)

## Origen i abast
- Font: Ajuntament de Barcelona, Portal Barcelona Dades.
- Taula: Canvis de domicili per sexe i districte de baixa i districte d'alta.
- URL: https://portaldades.ajuntament.barcelona.cat/ca/estad%C3%ADstiques/6i4tcqgth5
- Exportacio manual: un ZIP amb `Taula estadistica.csv` i `Metadata.txt`.
- Llicencia indicada a `Metadata.txt`: CC BY 4.0.
- Exportacio original: 1997-2025; periode del TFM: 2015-2025.
- Unitat publicada: nombre; la taula compta canvis de domicili, no necessàriament persones uniques.
- Dimensions: 10 districtes de baixa, 10 districtes d'alta, 2 sexes (Dona i Home) i 11 anys del TFM.
- No hi ha escala de barri ni informacio de titulacio academica en aquesta exportacio.
- CSV original: CP1252 (Windows-1252), separador `;` i dues files de capcalera.
- ZIP i MD5 dels dos fitxers interns verificats en el registre de procedencia.

## Integritat i disponibilitat (2015-2025)
- Graella completa: 2.200 cel.les = 11 anys x 10 districtes de baixa x 10 districtes d'alta x 2 sexes.
- Les 2.200 cel.les son numeriques; no hi ha `..`, `-`, buits ni altres simbols.
- No hi ha zeros publicats, claus duplicades ni combinacions absents.
- Dona: 1.100 cel.les numeriques; Home: 1.100 cel.les numeriques.
- Dins del mateix districte: 220 cel.les numeriques (10 parelles diagonals x 2 sexes x 11 anys).
- Entre districtes: 1.980 cel.les numeriques (90 parelles x 2 sexes x 11 anys).
- El nombre de cel.les no equival al nombre de canvis de domicili.

## Limitacions i decisions pendents
- Cal separar els canvis dins del mateix districte dels fluxos entre districtes.
- Les dades permeten desagregar els fluxos per sexe, pero no establir desplacament per gentrificacio ni causalitat.
- Aquesta font no proporciona directament moviments origen-destinacio entre barris.
- Verificar comparabilitat temporal dels districtes i de la definicio dels canvis (DAT-04).
- No interpretar automàticament els canvis de domicili com a persones diferents.
- Revisar la comparabilitat conceptual amb F008 (titulacio) abans de contrastar totals.
- L'auditoria inicial no defineix encara els indicadors de mobilitat residencial de D5.
- Harmonitzacio, comparabilitat i indicadors: DAT-03, DAT-04 i IND-01.

## Fitxers de seguiment
- `metadades/control_qualitat_F009.csv`: recompte per any.
- `metadades/disponibilitat_categories_F009.csv`: recompte per sexe, districte de baixa, districte d'alta i tipus de moviment.
- `metadades/registre_procedencia_F009.csv`: ZIP i empremtes MD5 dels fitxers interns.
- No s'han modificat originals ni registre de procedencia, i no s'han imputat dades.

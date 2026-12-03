# Control de qualitat - F016

Font: Open Data BCN - Cens de locals en planta baixa destinats a activitat economica.
Edicions originals: 2014, 2016, 2019, 2022 i 2024 (5 CSV).
Periode del TFM: 2015-2025; l'edicio de 2014 es conserva com a referencia historica.

## Cobertura i estructura

- 2014: 67433 registres; 19 camps; districtes=11, barris=74, seccions=no verificable; identificador=no verificable; duplicats d'identificador=no verificable; files identiques=989.
- 2016: 78033 registres; 34 camps; districtes=10, barris=73, seccions=no verificable; identificador=ID_BCN; duplicats d'identificador=0; files identiques=0.
- 2019: 80554 registres; 49 camps; districtes=10, barris=73, seccions=1083; identificador=ID_Bcn_2019; duplicats d'identificador=0; files identiques=0.
- 2022: 66088 registres; 49 camps; districtes=10, barris=73, seccions=1067; identificador=ID_Global; duplicats d'identificador=0; files identiques=0.
- 2024: 68024 registres; 49 camps; districtes=10, barris=73, seccions=1067; identificador=ID_Global; duplicats d'identificador=0; files identiques=0.
- Els camps i les categories s'han documentat per edicio, sense equiparar noms o universos.
- Les cobertures territorials compten codis diferents quan s'han identificat camps adequats.
- El valor 'no verificable' indica que el camp no s'ha identificat, no que hi hagi zero elements.

## Integritat i qualitat

- 360132 registres llegits en total i 5 MD5 coincidents amb el registre de procedencia.
- 989 files identiques duplicades (suma dels cinc CSV).
- Els identificadors repetits, si n'hi ha, no es tracten automaticament com a errors:
  poden respondre a la unitat de registre o a diversos usos/activitats per local.
- Els buits i les dades territorials no verificables queden detallats als CSV de control.
- No s'han alterat els fitxers originals ni s'han imputat valors absents.

## Comparabilitat i decisions pendents

- 2014 es anterior a l'ambit 2015-2025 i no se n'assumeix la comparabilitat.
- L'inventari inicial indica comparabilitat condicionada entre 2016 i 2019 i un
  canvi de l'univers dels locals el 2022; s'haura de contrastar documentalment.
- La comparacio de 2022 amb 2024 exigeix revisar equivalencies de categories.
- Els recomptes de files no equivalen necessariament a locals actius ni a establiments unics.
- La correspondencia de les delimitacions territorials s'avaluara en fases posteriors.
- Aquest control no construeix indicadors, no harmonitza categories i no atribueix causes.

## Fitxers reproduibles

- metadades/registre_procedencia_F016.csv
- metadades/control_qualitat_F016.csv
- metadades/camps_F016.csv
- metadades/categories_F016.csv

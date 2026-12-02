# Control de qualitat - GEO002

Font: Open Data BCN, conjunt `20170706-districtes-barris`.
Cartografia de referència: data efectiva de vigència pendent de confirmar.

## Fonts i estructura

- Quatre fitxers JSON originals: districtes, barris, AEB i seccions censals.
- Les geometries són WKT, no GeoJSON; lectura del camp geometria_etrs89 en EPSG:25831.
- El camp geometria_wgs84 es conserva a l'original i no es transforma.
- Integritat dels quatre originals comprovada amb els MD5 del registre.
- Solapament d'origen amb els recursos de `cartografia_AEB`.
- Les capes individuals no s'han considerat automàticament idèntiques al ZIP previ.

## Resultats del control

- Geometries analitzades: 1384.
- Geometries buides: 0.
- Geometries invalides: 0.
- Claus verificables: 3 de 4.
- Recompte de referència utilitzat només com a contrast, no com a correcció.

## Camps i claus
- Districtes: camps Codi_Districte, nom_districte.
- Districtes: clau Codi_Districte.
- Barris: camps codi_districte, nom_districte, codi_barri, nom_barri.
- Barris: clau codi_districte + codi_barri.
- AEB: camps codi_districte, nom_districte, codi_barri, nom_barri, aeb.
- AEB: clau codi_districte + codi_barri + aeb.
- Seccions_censals: camps codi_districte, nom_districte, codi_barri, nom_barri, codi_aeb, codi_seccio_censal.
- Seccions_censals: clau No identificades completament; comprovació pendent.

## Comprovacions pendents

- Confirmar la data efectiva de referència de cada capa.
- Interpretar les incidències geomètriques, si n'hi ha.
- Revisar claus no verificables amb la documentació d'atributs.
- Harmonització espacial i contrast de versions a DAT-04.
- No s'han modificat ni reparat les geometries originals.

## Fitxers reproduïbles

- metadades/control_qualitat_GEO002.csv
- metadades/registre_procedencia_GEO002.csv

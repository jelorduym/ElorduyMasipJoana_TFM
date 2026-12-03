# Control de qualitat - F015

Font: Open Data BCN - Nombre, superficie i valor dels locals cadastrals segons us i destinacio principal.
Periode: 2015-2025 (11 CSV originals).

## Estructura i cobertura

- 2015-2017: fitxers Loc_tip_des; classificacio Us_del_local i camps de barri/districte.
- 2018-2025: fitxers Locals_us_desti; seccio censal, Desc_us_desti_principal i Concepte.
- Les dues estructures no s'han harmonitzat ni considerat directament equivalents.
- Els codis territorials es conserven com a text; no es pressuposa estabilitat geometrica de les seccions.
- La presencia del camp Nombre no implica que tots els registres siguin recomptes de locals: cal interpretar Concepte.

## Resultats del control

- 211462 registres; 211462 valors amb format numeric reconegut.
- 0 valors protegits (..); 0 guions; 0 buits; 0 altres no numerics.
- 0 files amb claus buides i 0 claus duplicades.
- 1 registres amb Any diferent de l'any del fitxer.
- 2022_Locals_us_desti.csv: 2021: 1 (un registre amb Any=2021 en un CSV de 2022); 25.872 registres amb Any=2022. No es corregeix ni s'atribueix una causa.
- Anys amb incidencies estructurals o de valors/claus: 2022.
- Integritat MD5 verificada per a les onze anualitats; originals no modificats.
- Les categories i els conceptes observats es registren sense recodificar-los.
- Les claus duplicades es compten dins de cada esquema, amb els camps disponibles.

## Comparabilitat i tasques posteriors

- Canvi metodologic i de classificacio l'any 2018 documentat a l'inventari.
- Reclassificacio d'habitatges d'us turistic l'any 2021 documentada a l'inventari.
- No atribuir diferencies temporals exclusivament a aquests canvis sense analisi addicional.
- No assimilar locals cadastrals d'us Habitatge a habitatges principals ocupats.
- No sumar conceptes que representin magnituds diferents (nombre, superficie, valor).
- Verificar comparabilitat territorial, vigencia de seccions i harmonitzacio de categories en fases posteriors.
- No s'han agregat, imputat ni transformat els valors originals.

## Fitxers de verificacio

- metadades/control_qualitat_F015.csv
- metadades/categories_F015.csv
- metadades/registre_procedencia_F015.csv

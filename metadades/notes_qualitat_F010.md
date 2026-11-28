# F010 - Notes del control de qualitat (DAT-02.2)

## Origen i abast
- Font: Ajuntament de Barcelona, Open Data BCN.
- Conjunt: `pad_cdo_b_barri-des` (canvis de domicili per barri d'origen i destinacio).
- URL: https://opendata-ajuntament.barcelona.cat/data/ca/dataset/pad_cdo_b_barri-des
- Anualitats: 2015-2025, 11 CSV originals conservats a `dades/originals/F010/`.
- Variables: `Any`, `Codi_Barri` (origen), `Nom_Barri`, `Valor` i `CODI_BARRI_DEST` (destinacio).
- Els 73 codis de barri (1-73) apareixen cada any tant a origen com a destinacio.
- Els 11 MD5 originals estan verificats al registre de procedencia.

## Integritat i completitud (2015-2025)
- Graella potencial: 58.619 combinacions = 73 origens x 73 destinacions x 11 anys.
- Registres publicats: 47.815, dels quals 31.041 numerics i 16.774 amb `..`.
- Combinacions absents de la graella potencial: 10.804, totes entre barris diferents.
- Moviments dins del mateix barri: 803 registres publicats (796 numerics; 7 amb `..`); cap combinacio diagonal absent.
- Moviments entre barris diferents: 47.012 registres publicats (30.245 numerics; 16.767 amb `..`); 10.804 combinacions absents.
- No hi ha guions, zeros publicats, buits, altres simbols, claus buides ni duplicades.
- Tampoc no hi ha codis fora de 1-73 ni codis d'origen amb mes d'un nom dins d'un mateix any.
- Les combinacions absents no equivalen automaticament a zero; no s'han imputat valors.
- El simbol `..` s'ha conservat sense assignar-li cap valor numeric.

## Limitacions i decisions pendents
- Separar la diagonal (canvis dins d'un mateix barri) dels fluxos entre barris diferents.
- L'existencia de registres per tots els barris no demostra l'estabilitat de la delimitacio territorial; comprovar-la a DAT-04.
- Abans de sumar fluxos o calcular taxes, determinar el tractament de les combinacions absents i de `..` (DAT-03).
- No confondre nombre de canvis de domicili amb persones uniques ni inferir directament desplacament per gentrificacio.
- Comprovar la comparabilitat de F010 amb F008 i F009 abans de contrastar fluxos entre escales.
- Els indicadors definitius de fluxos i la seva interpretacio corresponen a IND-01 i ANA.

## Fitxers de seguiment
- `metadades/control_qualitat_F010.csv`: qualitat i completitud per any.
- `metadades/disponibilitat_categories_F010.csv`: disponibilitat per any i tipus de moviment.
- `metadades/registre_procedencia_F010.csv`: URLs i empremtes MD5 dels 11 CSV originals.
- Els originals i el registre de procedencia no es modifiquen.

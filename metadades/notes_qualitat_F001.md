# Control de qualitat - F001

**Font:** Open Data BCN, població per sexe i edat quinquennal (`pad_mdba_sexe_edat-q`).
**Període analitzat:** 2015–2025.

## Resultats del control de qualitat

- 11 CSV anuals; 105.580 registres en total.
- 73 barris i 233 AEB observats cada any.
- Dates de referència correctes, codificacions de sexe i edat validades i cap clau duplicada.
- 4.181 valors protegits (`..`) en el conjunt del període; no equivalen a zero.
- El 2025 canvia l'ordre de les columnes, sense impedir la lectura per nom.

## Categories especials i tractament

- `EDAT_Q = 21` significa «No consta», segons el diccionari `pad_dimensions` examinat.
- Aquesta categoria apareix en un registre els anys 2016, 2017 i 2018.
- Es conserven els fitxers originals sense modificacions; no s'imputen valors protegits ni absències a zero.

## Validacions complementàries ja efectuades

- **DAT-02.4:** correspondència dels 233 identificadors d'AEB amb F001-ALT als 11 anys i estabilitat dels codis observats al període.
- **DAT-02.4:** 90.739 grups plenament comparables entre les dues fonts, sense diferències de valor; F001 continua sent la font principal. Els altres 14.841 grups no compleixen els criteris de comparabilitat directa establerts.
- **DAT-02.5:** correspondència completa dels codis d'AEB amb la cartografia examinada. La comparació de les geometries identificades com a 2014 i recents detecta diferències, de manera que la coincidència dels codis no prova l'estabilitat dels límits.

## Qüestions pendents per a les fases següents

- Definir l'efecte dels valors protegits i de les absències en els indicadors i en l'agregació territorial; no imputar-los automàticament.
- Examinar la completitud de les combinacions territorials, de sexe i d'edat necessàries per als indicadors.
- Validar les regles d'agregació a barri i districte i els denominadors corresponents.
- Confirmar documentalment la vigència de les cartografies i definir una comprovació de sensibilitat als canvis geomètrics.

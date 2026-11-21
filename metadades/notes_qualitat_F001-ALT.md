# Control de qualitat - F001-ALT

**Font:** Open Data BCN, població per sexe i edat simple (`pad_mdba_sexe_edat-1`).
**Període analitzat:** 2015–2025.

## Resultats del control de qualitat

- 11 CSV anuals; 506.302 registres en total.
- 73 barris i 233 AEB observats cada any.
- Dates de referència correctes, codificacions de sexe i edat validades i cap clau duplicada.
- 32.423 valors protegits (`..`) en el conjunt del període; no equivalen a zero.
- El 2025 canvia l'ordre de les columnes, sense impedir la lectura per nom.

## Categories especials i tractament

- `EDAT_1 = 0–99`: edat en anys; `EDAT_1 = 100`: 100 anys o més.
- `EDAT_1 = 101` significa «No consta», segons el diccionari `pad_dimensions` examinat.
- La categoria `101` apareix un cop els anys 2016, 2017 i 2018: tres registres en total.
- Es conserven els fitxers originals sense modificacions; no s'imputen valors protegits ni absències a zero.

## Validacions complementàries ja efectuades

- **DAT-02.4:** correspondència dels 233 identificadors d'AEB amb F001 als 11 anys i estabilitat dels codis observats al període.
- **DAT-02.4:** 90.739 grups plenament comparables sense diferències de valor, després d'agrupar les edats simples; 14.841 grups no plenament comparables. D'aquests darrers, 14.781 s'han classificat en el diagnòstic per protecció a F001-ALT i 60 per incompletitud sense protecció, amb suma coincident en la comprovació efectuada.
- **DAT-02.5:** els codis territorials coincideixen amb les fonts cartogràfiques examinades, però s'han observat diferències entre les geometries de 2014 i les recents.

## Qüestions pendents per a les fases següents

- Precisar el significat de les edats simples absents en determinats grups i el seu efecte en els indicadors.
- Examinar la completitud de les combinacions territorials, de sexe i d'edat necessàries per als indicadors.
- Definir el tractament dels valors protegits, els denominadors i les regles d'agregació sense imputació automàtica.
- Confirmar documentalment la vigència de les cartografies i definir una comprovació de sensibilitat territorial.

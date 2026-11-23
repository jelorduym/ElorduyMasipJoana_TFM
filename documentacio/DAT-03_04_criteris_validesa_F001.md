# DAT-03.4 — Criteris de validesa dels agregats demogràfics F001

**TFM:** *Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en la dècada 2015–2025*
**Fase:** M3 · DAT-03 (tractament de valors absents i protegits)
**Estat:** Proposta de criteris metodològics, pendent d'incorporar a la redacció final del TFM i de la verificació territorial de DAT-04.

## 1. Fonts i abast

- **F001:** població per sexe i grup quinquennal d'edat, harmonitzada a `dades/intermedies/F001_harmonitzada_2015_2025.rds` (107.649 registres, inclosos els tres registres originals «No consta»).
- **F001-DEN i F001-DEN-SEX:** població total i per sexe, preparada a `dades/intermedies/F001_denominadors_AEB_2015_2025.rds` (7.689 registres).
- **Període:** 2015–2025, onze anualitats. **Escales:** AEB (233), barris (73) i districtes (10). **Sexe:** dones (1), homes (2) i conjunt de la població.
- Els grups d'edat examinats són **exploratoris**: 0–14, 15–29, 30–44, 45–64, 65–89 i 90+. No pressuposen que aquests siguin els indicadors definitius de gentrificació.

## 2. Regles de tractament i validesa

1. **Observat:** es conserva el recompte numèric original, sense transformacions ni imputacions.
2. **Protegit (`..`):** es manté `NA` i l'estat `protegit`; no es reconstrueix el recompte suprimit.
3. **Absent:** combinació esperada no publicada; es manté `NA` i l'estat `absent`, sense assumir valor zero.
4. **Agregat exacte:** només es calcula quan totes les cel·les que hi intervenen són observades. Una sola cel·la protegida o absent implica un agregat incomplet; el subtotal observat no es presenta com a total exacte.
5. **Sexe total:** un numerador conjunt només és complet si ho són totes les cel·les de dones i homes que l'integren.
6. **Percentatges:** només s'obtenen quan el numerador és complet, el denominador oficial corresponent és vàlid i ambdós comparteixen any, àmbit territorial i definició poblacional compatible. Els denominadors oficials no s'utilitzen per reconstruir cel·les protegides.
7. **«No consta» (`EDAT_Q = 21`):** els tres registres originals es conserven a F001, però resten fora dels sis grups d'edat examinats. La cobertura de grups d'edat no implica necessàriament exhaustivitat de totes les categories d'edat.
8. **Confidencialitat:** no es publiquen diferències residuals a escala petita com si fossin recomptes recuperats de cel·les protegides.

## 3. Tipus de comparació autoritzats per la disponibilitat de dades

- **Anual:** el numerador de l'agregat és complet en l'any que es publica.
- **2015–2025:** la mateixa unitat identificada per codi té agregats complets als dos extrems del període; això encara no acredita geometries territorials equivalents.
- **Sèrie anual completa:** la mateixa unitat té l'agregat complet en **totes les onze anualitats**. Deu de les onze no compta com a sèrie completa.
- Per als indicadors que combinin grups d'edat, les comprovacions s'han de repetir sobre **totes les cel·les efectivament implicades**; no es dedueix la seva validesa únicament dels percentatges globals de cobertura de grups individuals.

## 4. Resultats verificats — Sèries anuals completes

*Conjunt de dones i homes. Unitats amb agregats complets en tots els anys de 2015 a 2025.*

| Grup d'edat | AEB (de 233) | Barris (de 73) | Districtes (de 10) |
|---|---:|---:|---:|
| 0–14 | 233 (100 %) | 73 (100 %) | 10 (100 %) |
| 15–29 | 233 (100 %) | 73 (100 %) | 10 (100 %) |
| 30–44 | 233 (100 %) | 73 (100 %) | 10 (100 %) |
| 45–64 | 232 (99,6 %) | 72 (98,6 %) | 9 (90 %) |
| 65–89 | 230 (98,7 %) | 70 (95,9 %) | 8 (80 %) |
| 90+ | 0 (0 %) | 0 (0 %) | 0 (0 %) |

Com a contrast, per al grup 65–89 anys, hi ha **231 AEB i 71 barris** amb dades completes als dos extrems del període, però només **230 AEB i 70 barris** amb sèrie anual completa. Per tant, disponibilitat als extrems i disponibilitat longitudinal completa **no són intercanviables**.

La disponibilitat varia segons el sexe. Per exemple, per al grup 65–89 anys les sèries completes són 232 AEB en dones, 230 en homes i 230 per al total; aquestes diferències descriuen el tractament estadístic de les dades, no diferències substantives de la població.

## 5. Criteris d'ús per a IND-01

- **0–44 anys:** disponibilitat completa dels grups exploratoris; són candidats tècnicament sòlids, subjectes a justificació conceptual.
- **45–64 anys:** candidats viables, identificant els pocs casos incomplets.
- **65–89 anys:** candidats condicionats a la unitat, el sexe i el tipus de comparació; cap imputació automàtica.
- **90+:** no és viable construir un indicador territorial exacte general des de les cel·les de F001 sota la regla de completitud. Si cal estudiar aquesta franja, s'haurà d'examinar una altra font oficial o un altre plantejament documentat.
- **65+, població total per grups i edat mitjana:** no s'han de considerar automàticament complets; cal verificar la cobertura real de totes les edats que intervenen.

**No es fixa cap llindar mínim de cobertura ni cap ponderació o índex compost en aquesta fase.** Aquestes decisions requeriran justificació conceptual, empírica i eventual anàlisi de sensibilitat.

## 6. Límits i passos següents

La continuïtat dels identificadors i les assignacions administratives no prova l'estabilitat de les geometries. **DAT-04** ha de verificar els límits territorials i la comparabilitat espacial abans d'interpretar canvis com a evolució territorial real. **IND-01** ha de triar els grups i indicadors per la seva relació amb la gentrificació, no només per la seva disponibilitat.

### Evidència reproduïble

- `scripts/DAT-03_04_validesa_agregats_F001.R` — cobertura anual per sexe, grup i territori.
- `scripts/DAT-03_04_comparabilitat_temporal_F001.R` — parelles comparables 2015 i 2025.
- `scripts/DAT-03_04_serie_completa_F001.R` — sèries completes de les onze anualitats.

Tots tres diagnòstics s'han executat correctament a RStudio. No han escrit fitxers, modificat dades originals ni imputat valors.

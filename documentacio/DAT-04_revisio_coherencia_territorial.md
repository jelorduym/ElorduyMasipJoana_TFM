# DAT-04 – Revisió de coherència territorial

- **TFM:** Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en el període 2015–2025
- **Data de revisió:** 07/12/2026
- **Fonts:** GEO001 (geometries anuals de seccions censals), GEO002 (unitats administratives municipals) i F001-DEN (claus de correspondència secció–barri).
- **Àmbit:** municipi de Barcelona (73 barris).
**Estat:** diagnòstics DAT-04.1–DAT-04.4 executats; vigència exacta de GEO002 no confirmada; criteri cartogràfic d'aplicació provisional pendent d'implementació i de control de sensibilitat.

## 1. Objectiu i abast

Comprovar la integritat geomètrica de les seccions censals, l'estabilitat de les claus territorials i l'efecte dels canvis de límits sobre la comparabilitat temporal. La revisió utilitza els resultats dels scripts executats al projecte, sense editar els arxius originals ni els registres de procedència.

## 2. Resultats dels controls

### DAT-04.1a – Integritat geomètrica de GEO001 (2015–2025)

- 1.068 seccions censals de Barcelona en cadascuna de les 11 anualitats; codis no duplicats; geometries verificables i vàlides; EPSG:25831.
- 18 incidències de geometries invàlides en el conjunt de Catalunya, corresponents a dues seccions de fora de Barcelona repetides anualment entre 2015 i 2023.
- Cap de les 18 incidències afecta les seccions de Barcelona. No es requereix reparar-les per treballar amb les geometries filtrades al municipi.

### DAT-04.2 – Canvis a les seccions de Barcelona (GEO001, 2015 vs. 2025)

- 1.068 codis coincidents.
- 974 geometries topològicament iguals i **94 amb canvis topològics** (8,80 %). La revisió anterior havia identificat 93 canvis; el contrast topològic actual en confirma 94.
- 47 seccions presenten variacions absolutes d'àrea superiors a l'1 %.
- Màxim de variació absoluta d'àrea: 15,80333 %; màxima diferència simètrica relativa: 25,50984 %.
- Les diferències no s'han d'interpretar automàticament com a errors de la font.

### DAT-04.3 – Correspondència entre GEO001 i GEO002

- La clau de GEO002 formada per **codi de districte + codi de secció** és única per a les 1.068 seccions i coincideix amb GEO001 en tots dos anys extrems.
- Cap secció de GEO002 és topològicament idèntica a la geometria de GEO001 de 2015 o de 2025. Això indica diferències de traçat o precisió, no necessàriament errors.
- La variació absoluta d'àrea supera l'1 % en 412 seccions en la comparació amb 2015 i 408 en la comparació amb 2025. La diferència absoluta màxima arriba al 26,10732 %.
- **La data efectiva de vigència territorial de GEO002 no està confirmada.** La data d'actualització d'un recurs no equival necessàriament a l'any dels límits.

### DAT-04.4 – Geometries agregades als 73 barris

La correspondència secció–barri obtinguda de F001-DEN és estable: **1.068 de 1.068 seccions** mantenen l'assignació entre 2015 i 2025.

| Comparació | IoU mediana | IoU mínim | Barris amb IoU < 95 % | Barris amb canvi d'àrea > 1 % |
|---|---:|---:|---:|---:|
| GEO001 2015 vs. GEO002 (vigència no confirmada) | 98,78887 % | 87,19082 % | 6 | 23 |
| GEO001 2025 vs. GEO002 (vigència no confirmada) | 98,92766 % | 93,92643 % | 3 | 15 |
| GEO001 2015 vs. GEO001 2025 | 100,00000 % | 89,64942 % | **5** | 8 |

**Barris amb IoU inferior al 95 % entre GEO001 2015 i GEO001 2025**, ordenats de menor a major solapament:

| Codi | Barri | IoU (%) | Variació d'àrea (%) | Diferència simètrica (%) |
|---:|---|---:|---:|---:|
| 70 | el Besòs i el Maresme | 89,64942 | +3,95975 | 10,91549 |
| 03 | la Barceloneta | 91,57941 | +3,84151 | 8,79070 |
| 55 | Ciutat Meridiana | 93,33391 | +5,11581 | 6,89594 |
| 56 | Vallbona | 94,42584 | +4,03165 | 5,73397 |
| 22 | Vallvidrera, el Tibidabo i les Planes | 94,97739 | −0,74483 | 5,15199 |

*Nota:* IoU és l'àrea d'intersecció dividida per l'àrea d'unió, expressada en percentatge. El llindar del 95 % és **un criteri de cribratge per prioritzar revisions**, no un estàndard oficial de qualitat. La variació d'àrea no és equivalent al canvi total de límits.

## 3. Decisions metodològiques provisionals

1. **Indicadors estadístics per barri:** vincular cada observació amb el codi de barri i l'any de les dades. L'estabilitat dels codis i de les assignacions secció–barri permet evitar una redistribució espacial automàtica per als indicadors ja disponibles per barri; no acredita, però, la invariància física dels límits.
2. **Mapes comparatius:** estudiar l'ús d'una **única geometria de referència** (preferentment GEO001 2025, de vigència anual explícita) per representar els mateixos 73 codis als mapes del període, i documentar que les dades antigues se situen sobre una geometria de visualització comuna. És una proposta de visualització, no una harmonització de recomptes.
3. **Densitats, superfícies i superposicions espacials:** no suposar àrees constants. Utilitzar geometries amb any de referència acreditat i aplicar, quan calgui, una anàlisi de sensibilitat entre geometries de 2015 i 2025.
4. **Cinc barris prioritaris:** examinar l'efecte de la geometria de referència sobre els resultats territorials o els mapes dels barris 70, 03, 55, 56 i 22, sobretot si s'utilitzen densitats, superposicions o altres mesures dependents d'àrees.
5. **GEO002:** mantenir-la com a font municipal complementària de codis i cartografia; no atribuir-li sense prova un any concret de vigència ni utilitzar-la indistintament amb GEO001 per a càlculs de superfície.

## 4. Limitacions i tasques pendents

- Determinar, si la documentació oficial ho permet, la data de vigència real de la cartografia GEO002. Si no es pot verificar, deixar-la explícitament com a no confirmada.
- Abans de les figures definitives, fixar i justificar la geometria comuna per als mapes comparatius i comprovar la consistència amb els codis de la base analítica.
- Quan un indicador depengui d'àrea o d'unions geomètriques, verificar-ne la sensibilitat als canvis de límits, especialment en els cinc barris prioritaris.
- No afirmar que tot el territori és físicament invariant: **coincidència de codis i assignacions no equival a coincidència de geometries**.
- Aquesta revisió és un diagnòstic de consistència, no la producció de capes harmonitzades.

## 5. Reproductibilitat i fitxers derivats

**Scripts:**

- `scripts/DAT-04_01_diagnostic_geometries_GEO001.R`
- `scripts/DAT-04_02_comparacio_geometries_GEO001.R`
- `scripts/DAT-04_03_contrast_GEO001_GEO002.R`
- `scripts/DAT-04_04_coherencia_barris_GEO001_GEO002.R` (versió corregida)

**Resultats:**

- `metadades/DAT-04_01_resum_GEO001.csv`
- `metadades/DAT-04_01_geometries_invalides_GEO001.csv`
- `metadades/DAT-04_02_resum_GEO001_2015_2025.csv`
- `metadades/DAT-04_02_canvis_GEO001_2015_2025.csv`
- `metadades/DAT-04_03_contrast_GEO001_GEO002.csv`
- `metadades/DAT-04_04_resum_coherencia_barris.csv`
- `metadades/DAT-04_04_detall_coherencia_barris.csv`

**Procedència:** registres MD5 de GEO001, GEO002 i F001-DEN verificats als scripts; originals i registres de procedència no modificats. Els valors d'aquest document procedeixen de les sortides de consola comunicades per a DAT-04.1–4.4 i de la consulta final dels cinc barris.

## 6. Estat de tancament

**Bloc de diagnòstic territorial DAT-04.1–DAT-04.4: completat.** Es pot versionar amb la documentació. **Harmonització definitiva i tria cartogràfica per a mapes/indicadors dependents de superfície: pendents d'implementació i de justificació en les fases corresponents.**

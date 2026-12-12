# TFM · Gentrificació i transformacions urbanes a Barcelona (2015–2025)

**Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en el període 2015–2025**
Treball Final del Màster Universitari en Ciència de Dades, Universitat Oberta de Catalunya (UOC).

## Objectiu i abast

Projecte de recerca quantitativa, observacional i longitudinal amb fonts públiques. Estudia canvis demogràfics, educatius, d'origen, d'estructura dels domicilis, de mobilitat residencial i del mercat de l'habitatge. La unitat principal d'anàlisi són els **73 barris de Barcelona** durant **2015–2025** (803 combinacions barri–any); els fluxos interns de domicili es tracten als **10 districtes**, sense imputar-los als barris.

Els resultats **no són una classificació de barris gentrificats**, ni proven causalitat o desplaçament residencial involuntari. L'anàlisi de components principals s'utilitza com a diagnòstic exploratori, no com a índex sintètic.

## Estructura del projecte

| Ruta | Contingut |
|---|---|
| `scripts/` | Adquisició i control de fonts (DAT); integració (INT); indicadors (IND); anàlisi i robustesa (ANA); figures (VIS). |
| `metadades/` | Inventari de fonts, registres de procedència i MD5, controls de qualitat i cobertura. |
| `dades/originals/` | Originals descarregats, exclosos del repositori Git. |
| `dades/intermedies/` | Bases RDS de tractament i integració, exclosos de Git. |
| `resultats/taules/` | CSV d'indicadors, variacions, estadística i sensibilitat versionats. |
| `resultats/figures/VIS-01/` | 20 figures finals PNG i registres de generació. |
| `documentacio/` | Decisions metodològiques i guies específiques. |
| `renv.lock` | Dependències de R fixades per a l'entorn del projecte. |

## Ús i reproducció

1. Obriu el projecte a RStudio des de l'arrel del repositori. En un **entorn de prova aïllat**, restaureu les dependències declarades amb `renv::restore()` i comproveu-les amb `renv::status()`.
2. Consulteu l'inventari i els registres de `metadades/` per recuperar els originals de les fonts públiques. Sense aquests originals, el projecte **no es pot reconstruir completament offline**.
3. L'ordre lògic és **DAT → INT → IND → ANA → VIS**. Els scripts de cada fase tenen entrades concretes; **no hi ha encara una ordre única d'execució de principi a fi validada en una sessió neta**.
4. Podeu examinar directament els CSV de `resultats/taules/` i els PNG de `resultats/figures/VIS-01/` sense regenerar els originals.

Per a l'abast, les dependències i la seqüència d'scripts, consulteu **[Guia de reproducció de M3](documentacio/README_reproduccio_M3.md)**. Per a les convencions gràfiques i la còpia opcional al projecte LaTeX, consulteu **[Guia visual](documentacio/GUIA_VISUAL_i_EXECUCIO.md)**.

## Estat de la implementació M3

- **Commit `950c140`**: scripts i metadades de les fases INT, IND, ANA i VIS, documentació i `renv.lock`.
- **Commit `e7d4014`**: CSV dels resultats i figures definitives.
- La comprovació de `renv::status()` ha acabat sense incidències, i aquests commits s'han sincronitzat a `origin/main` (12/12/2026).
- **Pendent de validació**: reconstrucció integral des d'una sessió neta, verificació final de la maquetació i, si escau, ampliacions específiques. ANA-06 es concreta en la decisió justificada de no construir un índex compost principal.

## Dades i atribució

Les dades provenen principalment de l'Ajuntament de Barcelona, la Generalitat de Catalunya i l'INE. Els noms exactes, organismes, períodes i URL figuren a l'inventari de `metadades/`. Consulteu les condicions d'ús de cada font abans de redistribuir-ne els originals; no s'assumeix una llicència comuna per a tot el material. Aquest repositori no inclou automàticament els originals ni les dades personals de configuració.

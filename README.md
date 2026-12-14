# Treball Final del Màster Universitari en Ciència de Dades (Universitat Oberta de Catalunya) | Joana Elorduy Masip

**Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en el període 2015–2025**

## Objectiu i abast

Projecte quantitatiu, observacional i longitudinal amb fonts administratives i estadístiques públiques. Estudia canvis demogràfics, educatius, d'origen, de l'estructura dels domicilis, de mobilitat residencial i del mercat de l'habitatge. La unitat principal d'anàlisi són els **73 barris de Barcelona durant 2015–2025** (803 combinacions barri–any); la mobilitat interna residencial s'analitza als **10 districtes**, sense imputar-ne els moviments als barris.

Les dimensions principals són D1 (edat), D2 (educació), D3 (lloc de naixement), D4 (estructura dels domicilis), D5 (mobilitat residencial) i D6 (habitatge). Les anàlisis simultànies de D1–D4 i D6 utilitzen, quan correspon, una mostra comuna de **53 barris**. La PCA és un diagnòstic exploratori, no un índex ni una classificació de «barris gentrificats». Els resultats no proven causalitat ni desplaçament residencial involuntari.

## Estructura del repositori

| Ruta | Contingut |
|---|---|
| `scripts/` | Adquisició i control de fonts (DAT); integració (INT); indicadors (IND); anàlisi i robustesa (ANA); figures (VIS). |
| `metadades/` | Inventari de fonts, procedència, registres MD5, cobertures i controls de qualitat. |
| `dades/originals/` | Originals descarregats, exclosos de Git. |
| `dades/intermedies/` i `dades/processades/` | Bases derivades de treball, excloses de Git. |
| `resultats/taules/` | CSV d'indicadors, contrastos i anàlisis de sensibilitat. |
| `resultats/figures/VIS-01/` | 20 figures generades per `VIS-01_01` més la figura específica d'`ANA-10_02`. El registre automàtic de VIS-01 cobreix només les 20 primeres. |
| `documentacio/` | Decisions, guies de reproducció i notes metodològiques. |
| `renv.lock` | Dependències de R registrades. |

## Reproducció

1. Obriu el projecte a RStudio des de l'arrel del repositori. En un **entorn de prova aïllat**, restaureu dependències amb `renv::restore()` només després de revisar `renv.lock` i confirmeu-les amb `renv::status()`.
2. Consulteu l'inventari i els registres de `metadades/` per localitzar els originals. Els originals no es distribueixen al repositori i la reconstrucció completa **no és possible offline** sense aquests fitxers.
3. L'ordre general és **DAT → INT → IND → ANA → VIS**. Les dependències exactes i l'ordre dels pilots contextuals consten a la [Guia de reproducció M3](documentacio/README_reproduccio_M3.md).
4. Podeu examinar els CSV i els PNG publicats sense tornar a executar les anàlisis originals.

Per ampliar informació, vegeu la [guia visual](documentacio/GUIA_VISUAL_i_EXECUCIO.md).

## Traçabilitat i límits

Els commits històrics `950c140` (codi i metadades) i `e7d4014` (resultats i figures) corresponen a una etapa prèvia de M3; no s'han d'interpretar com els identificadors de les incorporacions d'ANA-09/ANA-10. Per identificar la versió actual d'aquestes incorporacions, consulteu l'historial Git del repositori.

Els registres de procedència permeten verificar els originals, però la presència de scripts, CSV i figures no certifica per si sola la reproducció integral d'un clon nou ni la comparabilitat de tots els universos estadístics.

## Dades i atribució

Les dades provenen principalment de l'Ajuntament de Barcelona, la Generalitat de Catalunya i l'INE. Les fonts, períodes i URL es recullen a l'inventari de `metadades/`. Verifiqueu les condicions d'atribució i reutilització de cada font abans de redistribuir originals o extractes; no s'assumeix una llicència comuna.

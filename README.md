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

1. Obriu una còpia independent del repositori a RStudio des de l'arrel del projecte. Reviseu `renv.lock`, restaureu les dependències amb `renv::restore()` i comproveu-les amb `renv::status()`.
2. Consulteu l'inventari i els registres de `metadades/` per recuperar i verificar els originals. Els originals no es distribueixen al repositori i no es pot reconstruir l'anàlisi sense aquestes entrades.
3. Separeu les bases intermèdies i les sortides de referència de la còpia abans d'executar el circuit **DAT → INT → IND → ANA → VIS**. L'ordre concret dels 32 scripts validats i les comprovacions consten a la [guia de reproducció M3](documentacio/README_reproduccio_M3.md).
4. Compareu els resultats regenerats amb el [registre de validació MD5](metadades/validacio_reproductibilitat_M3.csv). També podeu consultar els CSV i els PNG publicats sense executar les anàlisis.

Per ampliar informació, vegeu la [guia visual](documentacio/GUIA_VISUAL_i_EXECUCIO.md).

## Validació de reproductibilitat i traçabilitat

El **15/12/2026** es va reconstruir el circuit analític principal en una còpia local independent, amb R 4.6.1, Windows 11 de 64 bits i renv 1.3.1. Es van restaurar 44 paquets, verificar els 196 fitxers originals conservats i executar 32 scripts seqüencialment sense reutilitzar intermedis ni sortides de referència. **101 de 101 fitxers CSV i PNG comparats van coincidir exactament per MD5**, sense fitxers absents ni discrepàncies després de corregir VIS-01. La guia detalla l'abast i el procediment.

Aquesta comprovació acredita la reconstrucció a partir dels originals conservats en l'entorn utilitzat, no la redescàrrega integral de les fonts ni la reproducció en altres equips o sistemes. Tampoc acredita la comparabilitat de tots els universos estadístics.

El codi, els resultats i la documentació es versionen amb Git. La versió de lliurament s'identifica mitjançant una etiqueta Git al tancament de M3; l'historial conserva el detall dels canvis.

## Dades i atribució

Les dades provenen principalment de l'Ajuntament de Barcelona, la Generalitat de Catalunya i l'INE. Les fonts, períodes i URL es recullen a l'inventari de `metadades/`. Verifiqueu les condicions d'atribució i reutilització de cada font abans de redistribuir originals o extractes; no s'assumeix una llicència comuna.

# TFM · Orientacions de reproducció de M3

## Abast

Projecte R del TFM sobre les transformacions sociodemogràfiques i residencials a Barcelona, 2015–2025. Les observacions principals són els 73 barris en onze anualitats (803 barri–any); la mobilitat residencial D5 es tracta als deu districtes. Les anàlisis de dimensions simultànies empren una mostra comuna de 53 barris quan és necessari.

Aquesta guia descriu l'organització i les dependències generals **però no és una garantia d'execució integral de principi a fi**. Cal completar-ne la verificació des d'una sessió neta i, quan correspongui, de la nova descàrrega de fonts.

## Estructura

- `scripts/`: scripts per font i de diagnòstic DAT, integracions INT, indicadors IND, anàlisis ANA i figures VIS.
- `metadades/`: inventari, registres de procedència i cobertura, comprovacions de qualitat.
- `dades/originals/`: fitxers d'origen que no es publiquen automàticament a Git; s'han de recuperar de fonts obertes segons els scripts i els registres.
- `dades/intermedies/`: RDS derivats per harmonització i integració. Tampoc no s'han inclòs al control de versions.
- `resultats/taules/`: CSV derivats amb indicadors, estadístics i comprovacions.
- `resultats/figures/`: PNG originals de l'anàlisi; versions finals a `resultats/figures/VIS-01/`.
- `documentacio/`: criteris i decisions metodològiques i guies.
- `renv.lock`: dependències R registrades. **S'ha de revisar/actualitzar** perquè la còpia auditada no inclou tots els paquets que necessiten els scripts nous.

## Ordre lògic de treball (no és un orquestrador automàtic)

1. Preparació i adquisició DAT-01/02, amb originals i registres de procedència verificats.
2. Harmonització i denominadors DAT-03, diagnòstic de geometries DAT-04.
3. Integració `INT-01_01` a `INT-01_05`. Algunes integracions es basen en intermedis i registres de DAT-03.
4. Indicadors `IND-01_01` i `IND-01_02`, amb F017 per a preus reals.
5. Anàlisis `ANA-01_01`, `ANA-01_02`, `ANA-02_01`, `ANA-02_02`, `ANA-03_01`, `ANA-04_01`, `ANA-05_01`, `ANA-07_01`, `ANA-08_01`.
6. Figures `VIS-01_01`, que llegeix les taules ja disponibles i no modifica els valors.

L'ordre exacte dels scripts DAT-02 i DAT-03, les rutes dels originals i les dependències entre ells requereixen una comprovació final sobre l'arbre complet del projecte. **ANA-06** és una decisió metodològica documentada sobre la no-construcció d'un índex compost; no és un script d'R que falti executar.

## Dependències, abans del registre a Git

A RStudio i des de l'arrel del projecte:

```r
renv::status()
renv::dependencies()
```

Revisar en particular `ggplot2`, `readxl`, `viridisLite` (requerits pels scripts nous) i, si s'utilitza el dispositiu opcional, `ragg`. Una vegada comprovades les versions realment instal·lades i compatibles, regenerar el fitxer de bloqueig:

```r
renv::snapshot()
renv::status()
```

No editar manualment les versions de `renv.lock`. `renv::restore()` s'ha de provar només en un entorn aïllat o amb una còpia del projecte, per evitar canvis no desitjats a l'entorn de treball principal.

## Verificacions finals recomanades

- Els scripts utilitzen rutes relatives des de l'arrel del projecte R (les dades i els resultats no comparteixen carpeta amb LaTeX).
- Els codis de barris, anys i sexes són coherents; les claus no es dupliquen; els originals protegits no es tracten com a zeros.
- La base principal conté 803 barri–any, la desagregada per sexe conté 1606 registres i D5 inclou 110 districte–any, segons les sortides validades.
- Els mapes sobre GEO002 s'interpreten amb la limitació de la vigència temporal dels límits.
- Els 20 PNG de VIS-01 i les taules/figures incloses en la memòria concorden amb les sortides analítiques.
- Desar identificadors Git (hash del commit), versió d'R, `renv.lock`, estat del repositori i versió del PDF en la documentació del lliurament.

## Què lliurar i què no

Versionar scripts, documentació, metadades i `renv.lock` quan estiguin verificats. Seleccionar els CSV i PNG que siguin útils com a evidència de resultats, especialment les figures finals VIS-01 i les taules utilitzades a la memòria; no cal duplicar tots els PNG derivats d'ANA. Les dades originals i els RDS intermedis estan ignorats a `.gitignore`, i les seves fonts i procedència es documenten en els registres corresponents.

La disponibilitat de codi i metadades sense les dades originals no garanteix reproducció *offline* completa; aquesta dependència s'ha de declarar explícitament.

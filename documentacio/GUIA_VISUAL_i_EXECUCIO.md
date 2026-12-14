# VIS-01.1 · Figures finals i accessibilitat

## Finalitat i límits

L'script `scripts/VIS-01_01_regeneracio_figures_estil_UOC.R` regenera **20 figures** a partir de taules CSV analítiques ja validades i de la geometria GEO002, amb verificacions. **No descarrega originals ni torna a calcular els indicadors.** Els PNG originals d'ANA-01/02/04/08 no se sobreescriuen.

**Actualització M3 (14/12/2026):** `scripts/ANA-10_02_trajectoria_i_figura_F008.R` genera **una figura addicional** a `resultats/figures/VIS-01/ANA-10_02_perfil_educatiu_interdistrictal.png`. Per això hi pot haver **21 PNG** a la carpeta final: **20 regenerats per VIS-01.1 i 1 per ANA-10.2**. El registre automàtic de VIS-01.1 continua descrivint només les 20 figures que genera el seu propi script; no s'ha d'editar manualment.

## Convencions de disseny

- **Nivells**: seqüència perceptual `cividis`; els mapes de 2015 i 2025 comparteixen límits per indicador.
- **Canvis de signe mixt**: blau fosc per descens, neutre clar prop de zero i taronja terracota per increment. Zero com a punt de referència.
- **Canvis només positius**: escala seqüencial `cividis`.
- **Sense dades**: gris clar i contorn discontinu, sense confondre'ls amb zeros.
- **Gràfics temporals**: paleta blau fosc, taronja i verd blavós, amb formes o traços diferenciats per evitar codificar les sèries només amb color.
- **Peus de LaTeX**: títol numerat a `\caption[títol breu]{títol complet}`, nota amb `\notafigura{...}` i font amb `\fontfigura{...}`. No repetir aquests textos dins del PNG.

Les paletes s'han escollit per millorar-ne la distinció perceptual; això **no certifica** l'accessibilitat WCAG del PDF final ni la seva estructura d'etiquetatge.

### Criteris específics del gràfic ANA-10.2

La figura de perfil educatiu segueix la mateixa línia gràfica: fons blanc, blau marí, quadrícula discreta, tipografia homogènia i sense títol intern, que es reserva per al peu en LaTeX. La proporció es calcula únicament sobre **tres categories educatives de F008 amb cobertura numèrica completa**, no sobre tots els trasllats. La versió corregida es genera amb `ggplot2` i el PNG final és el que cal versionar.

## Execució només al projecte R (sense LaTeX)

Des de l'arrel del projecte R, amb les dependències de `renv` instal·lades i les taules IND/ANA necessàries disponibles:

```r
Sys.unsetenv("TFM_LATEX_DIR")
source("scripts/VIS-01_01_regeneracio_figures_estil_UOC.R")
```

Les 20 figures es generen a `resultats/figures/VIS-01/`, juntament amb `registre_figures_VIS-01.csv` i `auditoria_extrems_lloguer.csv`. Els PNG originals de `resultats/figures/` queden intactes.

Per generar **també** la figura addicional validada el 14/12/2026, després d'executar `ANA-10_01` (o si ja existeix la taula que produeix), executar:

```r
source("scripts/ANA-10_02_trajectoria_i_figura_F008.R", encoding = "UTF-8")
```

La còpia anterior de la figura pot quedar preservada localment com a `*_estil_anterior.png`: **no s'ha de publicar a Git**. La figura d'ANA-10.2 es copia separadament a `figures/grafics/` del projecte LaTeX; la sincronització opcional de VIS-01.1 no la inclou automàticament.

## Sincronització **opcional** amb el projecte LaTeX independent

La carpeta de TeXworks és externa al repositori R. La seva ruta personal **no està escrita a l'script versionat**. Per activar la còpia durant la sessió actual de RStudio, executa:

```r
Sys.setenv(TFM_LATEX_DIR = "C:/ruta/local/al/projecte/ElorduyMasipJoana_M3")
source("scripts/VIS-01_01_regeneracio_figures_estil_UOC.R")
```

El programa verifica que la carpeta existeixi i conté un `.tex`, copia 13 figures a `figures/mapes/` i 7 a `figures/grafics/`, i compara els MD5 originals amb els de les còpies. No modifica la resta de figures del projecte LaTeX.

Per desactivar la còpia en una execució posterior: `Sys.unsetenv("TFM_LATEX_DIR")`. Si es vol conservar l'opció entre sessions, es pot declarar `TFM_LATEX_DIR` en un `.Renviron` **personal, ignorat a Git**, sense posar rutes privades a fitxers versionats.

## Dependències i controls

Es necessiten `ggplot2`, `sf`, `jsonlite` i `viridisLite`. `ragg` es pot utilitzar com a dispositiu gràfic opcional quan està instal·lat. Les dependències s'han registrat a `renv.lock`, amb comprovació posterior satisfactòria de `renv::status()`.

La sortida de consola ha d'indicar 20 figures i, si hi ha ruta externa configurada, la sincronització correcta amb MD5 verificat. La consola valida la generació, però cal revisar després les imatges i el PDF en mida real; en particular, el mapa del canvi real del lloguer pot tenir valors extrems que comprimeixin el contrast de la majoria dels barris.

## Ús de Git

Les 20 figures originals de VIS-01.1 ja s'havien versionat en una etapa anterior de M3. La figura ANA-10.2 i el seu script es versionen en l'actualització d'ANA-09/ANA-10. Evitar duplicar les sèries originals `ANA-*.png` i les finals `VIS-01/*.png` sense justificació. No versionar carpetes personals de OneDrive, ni dades originals voluminoses, ni ZIP de còpia del projecte.

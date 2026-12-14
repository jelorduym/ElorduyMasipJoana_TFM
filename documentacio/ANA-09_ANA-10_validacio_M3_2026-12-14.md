# ANA-09 / ANA-10 · Evidències de validació i interpretació (14/12/2026)

**Objectiu.** Documentar els controls executats sobre les anàlisis contextuals i de mobilitat del TFM, diferenciant els resultats reproduïbles de les afirmacions que la font no permet validar.

## Càlculs i contrastos

| Bloc | Evidència | Límit interpretatiu |
|---|---|---|
| ANA-09.1 / F013 | 924 registres anuals, 84 territoris × 11 anys, mitjanes de 12 mesos | *Pes de l'atur* no és taxa EPA; comprovar continuïtat metodològica |
| ANA-09.2 / F003 | 756 registres, 84 territoris × 9 anys (2015–2023); ponderació de seccions per població | Renda estimada derivada, no renda oficial per barri |
| ANA-09.3 | Correlacions exploratòries de F013 i F003 amb lloguer real D6 | Sense causalitat; períodes i nombres de barris segons variable |
| ANA-09.4 / F013 | Sensibilitat mitjana anual vs desembre, ρ de canvis = +0,989 (73 barris) | Estabilitat de rang no prova identitat conceptual |
| ANA-09.4 / F003-ALT | Rang de 10 districtes: ρ = 1,000 (2015–2022), 0,988 (2023) | No equiparar valors en euros ni fusionar les dues sèries |
| ANA-10.1 / F008 | 3.300 cel·les numèriques de tres categories, 11 anys × 10 × 10 × 3 | No representa totes sis categories; cap inferència de desplaçament |
| ANA-10.1 / F009 | Comparació parcial amb totals F009; saldos interdistrictals per categoria-any sumen 0 | No garanteix univers estadístic idèntic ni integritat de categories absents |

## Execució local confirmada el 14 de desembre de 2026

A RStudio es van executar, des de l'arrel del projecte:

```r
source("scripts/ANA-09_05_contrast_publicacio_RDL_2021.R", encoding = "UTF-8")
source("scripts/ANA-10_02_trajectoria_i_figura_F008.R", encoding = "UTF-8")
renv::status()
```

L'usuària va aportar la consola amb aquestes comprovacions:

- **ANA-09.5:** 5 observacions de renda municipal publicada contra renda F003 ponderada (2021). Barcelona: **21.642 €** publicats, **21.916,55 €** derivats (**+1,268611 %**). Ciutat Vella **+5,374142 %**; Sarrià–Sant Gervasi **−7,595287 %**; les Tres Torres **−9,763878 %**; Ciutat Meridiana **+10,596213 %**. No considerar aquests imports intercanviables. Referència externa: Ajuntament de Barcelona (2024), *La renda de les llars a Barcelona 2021*, pàg. 5–6; URL indicada a l'script ANA-09.5.
- **ANA-10.2:** 11 registres anuals de la categoria universitaris/CFGS condicionada al subconjunt de tres categories (2015: **46,81275 %**; 2025: **53,30155 %**). El 2019 era **52,28660 %**, el 2020 **53,55817 %**, i el 2021 **51,62255 %**: la trajectòria **no és monòtona**.
- Les comprovacions `stopifnot` posteriors van passar: **5 files** del CSV ANA-09.5, **11 files** del CSV ANA-10.2, percentatges dels extrems i existència del PNG `resultats/figures/VIS-01/ANA-10_02_perfil_educatiu_interdistrictal.png`.
- `renv::status()` va informar: **«No issues found -- the project is in a consistent state.»**

Això acredita l'execució i els controls de **dos scripts concrets**. No acredita una reconstrucció completa del projecte des d'un clon nou ni valida el total dels imports oficials de renda.

## Decisions per al lliurament M3

1. Integrar ANA-09 com a **context socioeconòmic**, amb limitacions de les fonts i els períodes, sense afegir D7/D8 ni variar la PCA.
2. Integrar ANA-10 dins **D5**, com a composició educativa de fluxos interdistrictals d'un subconjunt publicat, no com a total de persones titulades ni com a prova de substitució residencial.
3. Conservar les fonts F003-ALT i F009 com a **contrastos**, sense fusionar recomptes ni assumir equivalència d'universos.
4. Reservar F014 / ANA-11.1 per a un pilot posterior a M3, sense versionar-lo com a resultat final de l'entrega.
5. Conservar l'estètica del PNG ANA-10.2 validat i les taules multipàgina de la memòria LaTeX.

## Evidències a conservar en Git

Els **set scripts R** ANA-09.1–5 i ANA-10.1–2, els **onze CSV** d'aquestes anàlisis, el **PNG final corregit** i aquesta nota, junt amb el README i les guies. Cal contrastar la llista amb `git status` abans de fer `git add` i assegurar que no s'hi inclouen originals o fitxers de prova.

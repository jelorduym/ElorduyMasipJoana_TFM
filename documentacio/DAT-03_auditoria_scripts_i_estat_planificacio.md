# Auditoria final de scripts i contrast amb la planificació del TFM

- **Data:** 08/12/2026
- **Base:** ZIP del projecte (fotografia anterior a DAT-03.9), scripts i informes de revisió, i apartat «Planificació del treball» de `ElorduyMasipJoana_M3.tex`.
- **Tipus de comprovació:** revisió estàtica i documental; no s'han reexecutat els 101 scripts. Aquesta auditoria no canvia el repositori local de l'usuari.

## 1. Revisió i eventual neteja de scripts

**101 scripts `.R` a la carpeta `scripts/` del ZIP**, repartits així:

| Bloc | Scripts | Decisió |
|---|---:|---|
| DAT-01 | 1 | Conservar; validar inventari i marcar-ne l'estat històric |
| DAT-02 tríada 01–03 | 81 | Conservar; adquisició, control i traçabilitat de 27 fonts |
| DAT-02 complements 04–06 | 3 | Conservar; contrast demogràfic, AEB i completitud |
| DAT-03 | 12 | Conservar 11; examinar arxivament de l'exploratori `DAT-03_02_impacte_agregacions_F001.R` |
| DAT-04 | 4 | Conservar; diagnòstics territorials diferenciats |
| **Total** | **101** | **No fer neteja massiva** |

**Fora de la fotografia ZIP però coneguts per la conversa:** `DAT-03_09_coherencia_F005_F005-ALT.R` (ja executat per l'usuari, s'ha de mantenir) i `IND-01_01_estoc_educatiu_D2.R` (esborrany proposat, **no executar encara**). No assumir-ne presència o versionat local fins a la comprovació de Git.

### Únic candidat raonable a arxivament

`scripts/DAT-03_02_impacte_agregacions_F001.R` només llegeix originals i imprimeix un resum de completitud per a 0–89, 90+ i 0–100+ a AEB, barri i districte. No genera arxius ni és esmentat en altres scripts o documents del ZIP. Se solapa parcialment amb els diagnòstics DAT-03.4, però inclou agrupacions **no exactament idèntiques**. **Decisió:** no eliminar-lo ara. Si es vol simplificar més endavant, conservar-ne la prova de resultats i arxivar el codi mitjançant Git després de verificar que cap figura/taula el necessita. Moure'l a una subcarpeta també pot alterar les rutes de reproducció.

### Dependències que impedeixen simplificar sense revisió

```text
DAT-03_03_harmonitzacio_F001.R
    → dades/intermedies/F001_harmonitzada_2015_2025.rds
    → DAT-03_03_contrast_F001_denominadors.R i DAT-03_04_*.R

DAT-03_03_denominadors_AEB.R
    → dades/intermedies/F001_denominadors_AEB_2015_2025.rds
    → DAT-03_03_contrast_F001_denominadors.R i DAT-03_04_*.R

DAT-03_06_diagnostic_denominador_D2.R
    → metadades/DAT-03_06_detall_denominador_D2.csv
    → DAT-03_07_alternativa_denominador_D2.R
    → metadades/DAT-03_07_detall_denominador_D2.csv
    → DAT-03_08_consolidacio_denominador_D2.R
    → metadades/DAT-03_08_detall_denominador_D2.csv
```

La taula annexa `DAT-03_inventari_i_decisions_scripts.csv` llista els 101 scripts del ZIP i els dos fitxers esmentats després, amb decisió individual i motivació.

## 2. Contrast estricte amb el Gantt de la memòria

La planificació de `ElorduyMasipJoana_M3.tex` defineix M3 (26/10/2026–15/12/2026) i, **literalment**, les tasques següents. Cal separar els resultats parcials del significat íntegre de cada codi:

| Codi | Abast planificat | Estat verificable el 08/12/2026 | Es pot marcar complet al Gantt? |
|---|---|---|---|
| **DAT-01** | Preparació entorn R, repositori, inventari | Entorn, Git, 29 fonts inventariades, dependències renv; repo sincronitzat després de DAT-04 | **Sí** |
| **DAT-02** | Obtenció, neteja, transformació i integració | Procedència i controls de qualitat de 29 fonts; 81 scripts per 27, dos denominadors addicionals; transformació/integració de **totes** les variables del nucli no finalitzada | **No del tot**: adquisició/QA sí, integració pendent |
| **DAT-03** | Tractament d'absents/protegits i harmonització de categories | Revisades sis dimensions; scripts i decisions operatives per D1/D2/D4/D6, límits D3/D5; selecció/càlcul final en curs | **Quasi**, com a revisió; no tot el tractament final |
| **DAT-04** | Verificació comparabilitat temporal i harmonització territorial | DAT-04.1–04.4 executats, documentats i versionats; cartografia operativa definitiva per a mapes/densitats pendent | **Parcial**: diagnòstics sí, harmonització final no |
| **IND-01** | Indicadors, situació inicial, canvi i situació final | Cap taula d'indicadors validada; esborrany D2 no executat | **No** |
| **ANA-01–ANA-07** | Exploració, anàlisi espacial, fluxos, relacions, índex si escau, sensibilitat | Fonts revisades, però anàlisis substantives encara no realitzades de manera sistemàtica | **No** |
| **VIS-01–VIS-03** | Visualització, interacció opcional, accessibilitat i validació | Eines i criteris previstos; resultats finals pendents | **No** |

**Per tant:** sí que es podrà marcar tancada la **fase inicial de catalogació, control de qualitat, diagnòstic de disponibilitat i decisions de preparació** després d'incorporar la documentació i fer el commit. No equival encara a tenir completes íntegrament DAT-02, DAT-03 i DAT-04 tal com figuren al Gantt.

### Desviació temporal respecte del Gantt original

- Gantt inicial: DAT-01 26/10–02/11; DAT-02 30/10–10/11; DAT-03 02/11–12/11; DAT-04 06/11–16/11; IND-01 17/11–25/11.
- Data de l'auditoria: **08/12/2026**. L'M3 té fita el **15/12/2026** i la memòria definitiva el **05/01/2027** segons la planificació de la memòria.
- L'avanç real en verificació de dades és elevat, però l'execució d'IND/ANA/VIS va per darrere de les dates inicials. Cal **recalendaritzar per prioritats**; no presentar el Gantt antic com a calendari real complert.

## 3. Accions de tancament documental, sense tocar els originals

1. Incorporar el document consolidat `DAT-03_consolidacio_revisio_metodologica.md` a `documentacio/`.
2. Afegir aquesta auditoria i, opcionalment, l'inventari CSV a `documentacio/` o `metadades/` (segons criteri del projecte).
3. Comprovar que `scripts/DAT-03_09_coherencia_F005_F005-ALT.R` i els seus **dos CSV** són a la carpeta local actual, perquè la fotografia del ZIP és anterior.
4. Marcar el document DAT-01 com a **fotografia històrica** (27 fonts i remot pendent eren certes llavors); no esborrar-ne l'historial.
5. Afegir una nota d'actualització a `documentacio/DAT-03_04_criteris_validesa_F001.md`: DAT-04.1–04.4 s'han executat i les geometries han canviat en alguns àmbits.
6. Actualitzar **selectivament** a l'inventari/metadades: GEO001 (94 canvis topològics entre extrems, diferent del diagnòstic inicial), GEO002 (claus verificades; vigència temporal pendent), F002/F002-ALT (diagnòstic i denominador), F005/F005-ALT (contrastos) i notes de F011/F012/F017. No reescriure automàticament el CSV sense validar les columnes.
7. Conservar els scripts actuals. No incorporar encara l'esborrany IND-01 com a resultat final, ni retirar scripts de la tríada.
8. Verificar `git status --short`, `git diff --cached --check` i fer commit/push **només després de revisar la llista de fitxers**.

## 4. Límits de la revisió

- El ZIP és una **fotografia** i no garanteix l'estat actual de la carpeta Windows després de l'última execució.
- S'han inspeccionat els scripts i les dependències de fitxers per lectura estàtica, però **no s'ha executat una prova completa des d'una sessió R neta**.
- Cap fitxer de l'usuari s'ha suprimit, mogut ni sobreescrit. Les notes són documents de tancament **proposats**, no commit de Git ni validació dels indicadors.

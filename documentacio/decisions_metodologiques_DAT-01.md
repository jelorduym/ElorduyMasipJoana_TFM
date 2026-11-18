# Decisions metodològiques — DAT-01

**Treball:** *Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en el període 2015–2025*

**Estat:** criteris metodològics aprovats provisionalment; fórmules i disponibilitat de dades subjectes a validació empírica.

## 1. Abast i preguntes de recerca

- **P1:** descriure l'evolució temporal i els patrons espacials de les dimensions de gentrificació.
- **P2:** examinar relacions, complementarietats i possibles redundàncies entre dimensions.
- **P3:** avaluar la sensibilitat dels resultats a definicions, indicadors, escales i transformacions alternatives.
- El període de referència és **2015–2025** (onze anys naturals observables, deu anys entre extrems). Cada font conservarà la cobertura temporal efectiva.

## 2. Arquitectura territorial i dimensions

- **Escala principal:** 73 barris de Barcelona. Nucli de comparació integrada **provisional**: D1 (demografia), D2 (educació), D4 (llars) i D6 (habitatge).
- **Escala complementària:** 10 districtes per examinar D3 (origen detallat segons països/IDH) i D5 (fluxos i substitució socioeducativa), i contrastar les sis dimensions quan les dades siguin compatibles.
- **Escala de detall:** seccions censals i AEB quan la disponibilitat i les delimitacions ho permetin.
- D3 segons continents a barri no equival a D3 segons IDH a districte. Els moviments entre barris no equivalen a la substitució socioeducativa entre entrades i sortides.
- **No** es desagregaran artificialment dades de districte. Quan s'agreguin taxes o percentatges, es recalcularan amb numeradors i denominadors, no mitjançant mitjanes simples.

## 3. Selecció d'indicadors

- Es distingiran els indicadors per **anàlisi descriptiva** dels possibles candidats per a una **síntesi composta**.
- D2 (estoc educatiu resident) i D5 (fluxos residencials) es mantindran com a fenòmens diferenciats, tot examinant la seva relació.
- D6 mantindrà lloguer i compravenda per separat; en una eventual síntesi s'evitarà duplicar el pes residencial. El lloguer és candidat inicial, pendent de comparació empírica.
- Cap índex parcial a barri s'etiquetarà com a mesura completa de les sis dimensions.
- Les definicions exactes, els denominadors i les categories de D2, D3 i D5 requereixen verificació en les dades originals i, quan pertoqui, en la literatura de referència.

## 4. Comparabilitat temporal i situació inicial

- Per a cada indicador comparable s'estudiaran **situació inicial**, **canvi**, **situació final** i **trajectòria anual**, quan existeixi.
- Les proporcions s'expressaran preferentment en **punts percentuals** de canvi; els preus, en **variació percentual real**; les taxes i ràtios, en les seves unitats pròpies.
- No s'extrapolaran anys absents, ni es concatenaran sèries de fonts diferents sense comprovar-ne la compatibilitat.
- Es caracteritzarà el punt de partida amb les variables pertinents i fiables; per a una possible classificació es prioritzarà una selecció reduïda i justificada (renda, capital educatiu i mercat residencial; atur com a possible complement).
- Cap barri quedarà exclòs automàticament en funció de la situació socioeconòmica inicial. Els possibles llindars d'elegibilitat es reservaran a l'anàlisi de sensibilitat.

## 5. Normalització, ponderació i sensibilitat

- Es conservaran els indicadors en **unitats originals**. La normalització només s'aplicarà quan sigui necessària, amb criteris coherents entre anys.
- Abans de combinar variables, s'examinaran correlacions, distribucions, valors atípics i possibles redundàncies.
- No es fixaran pesos ni llindars territorials de gentrificació abans de justificar-los i avaluar-ne la sensibilitat.
- Es distingiran els llindars **conceptuals**, de **qualitat de dades** i de **classificació territorial**.
- Les comparacions metodològiques utilitzaran les mateixes unitats territorials i temporals sempre que sigui possible, distingint l'efecte del mètode de l'efecte de la cobertura.
- La construcció d'un **índex compost és opcional**: no és un requisit per respondre P1–P3. Les anàlisis descriptives, de relacions i de sensibilitat tenen prioritat.

## 6. Limitacions d'interpretació

- Les dades territorials agregades no permeten identificar per si soles **desplaçament residencial involuntari** ni establir causalitat.
- Les variables contextuals (renda, atur, turisme, cadastre i comerç) no es convertiran automàticament en noves dimensions principals.
- La perspectiva de gènere s'aplicarà quan les fonts permetin una desagregació per sexe interpretable; no s'inferiran encreuaments no observats.
- Les comparacions conjuntes entre deu districtes s'interpretaran amb prudència estadística.

## 7. Estat tècnic i comprovacions pendents

**Comprovat al final de DAT-01:** repositori Git local a `main`, arbre de treball net, últim commit anterior `1dddf55`; `renv.lock` present i `renv::status()` consistent; `metadades/inventari_fonts.csv` amb 27 registres i 14 columnes, sense identificadors duplicats o buits; `metadades/pad_dimensions.csv` existent.

**Pendent:** configuració del repositori remot de GitHub (cap remot registrat a `git remote -v`). La comprovació estructural de l'inventari no substitueix la validació del contingut de les fonts.

**Trasllat de comprovacions:**

- **DAT-02:** descàrrega, estructura, cobertura efectiva i integració de fonts.
- **DAT-03:** dades absents o protegides, categories educatives, denominadors i control de qualitat.
- **DAT-04:** compatibilitat de períodes i geometries, agregacions territorials.
- **IND-01:** fórmules definitives i càlcul dels indicadors.
- **ANA-04–ANA-07:** relacions i redundància, valoració d'un índex compost, alternatives i sensibilitat.

**Fitxers de referència:** `metadades/inventari_fonts.csv`, `metadades/pad_dimensions.csv`, la matriu metodològica de treball (fora del repositori) i la memòria del TFM.

> Aquest document registra decisions aprovades i pendents de verificació; no certifica encara la viabilitat empírica de tots els indicadors candidats.

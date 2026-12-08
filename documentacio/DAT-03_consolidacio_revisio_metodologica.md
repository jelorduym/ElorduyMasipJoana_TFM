# DAT-03 — Consolidació de la revisió metodològica prèvia als indicadors

- **TFM:** *Anàlisi multidimensional de la gentrificació a la ciutat de Barcelona: evolució espacial i factors associats en el període 2015–2025*
- **Data:** 08/12/2026
- **Base:** fotografia `ElorduyMasipJoana_TFM.zip`, `ElorduyMasipJoana_M3.tex`, registres i resultats DAT-02–DAT-04, controls executats a RStudio i notes de revisió D2 i D3/D5/D6.
- **Abast:** registre consolidat de decisions de preparació; **no** inclou encara el càlcul dels indicadors ni una certificació de totes les transformacions.

## 1. Decisions transversals confirmades

- **Univers prioritari:** 73 barris i període 2015–2025, sempre respectant la cobertura efectiva de cada font; districtes, AEB i seccions són escales de suport o d'anàlisi complementària.
- **Regla de dades protegides i absents:** `..`, `nd`, `n.d.`, guions i combinacions sense registre **no són zeros**. El seu significat es conserva segons la font. Les agregacions exactes exigeixen tots els components observats; no imputar ni recuperar cel·les protegides per diferència.
- **Unitats:** proporcions i diferències en punts percentuals; preus originals en €/m² i variació nominal/real diferenciades; fluxos amb denominadors i períodes propis. Mai fer mitjanes simples de percentatges o sumar preus mitjans per obtenir agregats.
- **Anàlisi completa vs parcial:** conservar els 73 barris al conjunt de referència. Les absències es consignaran per indicador/any/sexe; els subconjunts complets per als extrems o per a onze anys es definiran només en l'anàlisi corresponent, no com a exclusió general.
- **Interpretació:** transformacions agregades no proven causalitat ni desplaçament forçat. La composició de la població, les variacions de preu i la mobilitat necessiten interpretació conjunta.
- **Índex compost:** opcional i no fixat; no assignar pesos ni classificacions a priori.

## 2. Decisions per dimensions

### D1 — Demografia (nucli principal)

- **Fonts:** F001 (sexe × grup quinquennal) i F001-DEN/F001-DEN-SEX com a denominadors oficials.
- **Validació:** harmonització i controls DAT-03.3–DAT-03.4; denominador positiu i compatible per barri-any-sexe. Grups adults 20–39 i 25–39 amb cobertura completa als 73 barris, dos sexes i onze anys (comprovació directa de la revisió).
- **Proposta operativa per a IND-01:** 25–39 anys com a grup principal de població adulta jove, 20–39 com a alternativa de sensibilitat, pendent de justificar-ne l'elecció conceptual a l'apartat de metodologia.
- **Restriccions:** 90+ no és una sèrie territorial completa si s'exigeixen els grups originals numèrics; no deduir que el total 65+ o l'edat mitjana són complets. L'EDAT_Q=21 «No consta» (tres registres en 2016–2018) es conserva en originals i no entra als grups adults.
- **Estat:** diagnòstic de viabilitat tancat; càlcul final pendent d'IND-01.

### D2 — Educació (nucli principal)

- **Font principal candidata:** F002, categoria 5 = *estudis universitaris i CFGS de grau superior*; no anomenar-la «universitaris» exclusivament. F002-ALT és només contrast o complement acotat.
- **Numerador:** 1.606/1.606 combinacions barri–sexe–any amb categoria 5 completa.
- **Denominador de població de 16 anys i més:** DAT-03.8, segons prioritat: total oficial menys menors de 16 (via directa), versió demogràfica híbrida (F001 0–14 i F001-ALT edat 15) i, subsidiàriament, sis categories completes de F002. Cobertura **1.553/1.606 = 96,7 %**; **53 absències**, 24 grups recuperats només amb F002. Conservar-ne l'origen.
- **Validació:** 340 coincidències exactes entre F002 i denominador demogràfic en els casos de comparació (DAT-03.8). Entre F002 i F002-ALT hi ha 380 comparacions exactes globals, però només 15 per a la categoria 5; no afirmar equivalència de fonts.
- **Univers disponible:** 68/73 barris amb els dos sexes als extrems 2015/2025, 62/73 ambdós sexes durant onze anys; 53 absències concentrades en 11 barris, incloent-hi la Clota, les Corts i la Dreta de l'Eixample. No eliminar aquests barris dels altres indicadors.
- **Advertiment temporal:** la categoria 6 «No consta» pateix una discontinuïtat molt acusada el 2024–2025; una nota municipal menciona adaptacions de codificació, però no n'atribueix automàticament la causa concreta als CSV F002. Comparar resultats 2015–2023 i 2015–2025 quan hi hagi indicador, amb cautela.
- **Estat:** diagnòstic i denominador candidat documentats; indicador i sensibilitat pendents d'IND-01/ANA-07.

### D4 — Llars i domicilis (nucli principal)

- **Fonts:** F005 (estructura del domicili) i F005-ALT (nombre de persones), sense assumir que els numeradors «unipersonal adult» i «una persona» són intercanviables.
- **Contrast DAT-03.9:** totals de ciutat idèntics en els 11 anys; entre 2020–2025 concordança per secció; 2015–2019 hi ha 82 discrepàncies de secció de com a màxim 2 domicilis, i sis diferències per barri en els codis 70 i 71 que es compensen.
- **Proposta de variable:** domicilis unipersonals adults amb F005 codis 1–4, o unipersonals de totes les edats amb F005-ALT categoria 1, **mantenint les definicions separades**. El denominador ha de ser el nombre de domicilis de la mateixa font, any i àmbit, amb comprovació de completesa.
- **Advertiments:** F005 té 812 absències de registre al codi 10; F005-ALT registra 3.857 absències en la graella de control. El text del codi 8 pot semblar solapat amb els codis 5–7 i no identifica per si sol «convivència no familiar». El contrast de totals és favorable a la coherència operativa, però no prova exclusivitat semàntica; no derivar indicadors de convivència no familiar sense definició específica.
- **Estat:** contrast i criteris d'ús revisats; denominador exacte i indicadors concrets s'han de validar quan s'implementin.

### D6 — Mercat de l'habitatge (nucli principal)

- **F011 lloguer:** 793/803 observacions barri-any de lloguer €/m²/mes disponibles; les altres 10 sense preu numèric útil.
- **F012 compravenda:** 783/803 observacions barri-any amb preu positiu d'habitatge usat €/m² construït; 18 zeros publicats i 2 `n.d.` a aquesta variable es conservaran com a no disponibles per als càlculs de preu.
- **F017:** IPC provincial de Barcelona, mitjana anual i base 2025=100 (2015–2025), candidat per expressar variacions reals sense perdre les sèries nominals.
- **Regles:** cap preu zero s'interpretarà com a preu real de mercat; un zero de preu no és un zero d'operacions. No fer mitjanes simples de preus mitjans de barris per obtenir preus de ciutat, ni tractar la mostra de contractes/operacions com tot el parc.
- **Context:** F014 (turisme), F015 (cadastre) i F016 (comerç) separats del nucli, amb limitacions pròpies.
- **Estat:** cobertura i tractament provisional documentats; càlcul d'evolució nominal/real i proves de sensibilitat pendents.

### D3 — Origen (anàlisi complementària)

- **F004** per barri; F004-ALT, F004-INE i F004-PAIS com a complements a escales i definicions diferents.
- **Cobertura a 25–39 anys**, dos sexes i onze anualitats (1.606 grups): nascuts a Barcelona 1.604 complets; resta UE 1.390; resta món 1.595; resta UE + resta món 1.390. En aquest últim cas, 58 barris tenen ambdós sexes als dos extrems i 57 durant onze anys.
- **Restriccions:** no sumar totes les edats si hi ha `..` o registres absents; no equiparar país de naixement, nacionalitat i classe social. Revisar l'efecte de les classificacions territorials (p. ex., pertinença a la UE) al llarg del temps.
- **Estat:** viabilitat revisada; no incloure automàticament D3 al panell de nucli.

### D5 — Mobilitat residencial (anàlisi complementària)

- **F009:** 2.200/2.200 cel·les numèriques, districte i sexe; principal candidata per a anàlisi complementària de mobilitat.
- **F010:** matriu de barri incompleta, amb 16.774 protegits i 10.804 combinacions absents; diagonal origen=destinació: 796/803 observacions numèriques. No sumar només fluxos visibles per obtenir entrades, sortides o saldo de barri.
- **F006–F008:** fluxos per districte amb supressions/guions; només subanàlisis amb cobertura demostrable.
- **Restriccions:** separar canvis dins el mateix districte/barri i desplaçaments entre unitats; no identificar canvi de domicili amb expulsió involuntària.
- **Estat:** escala i límits d'ús revisats; indicadors complementaris opcionals a concretar després del nucli.

## 3. Territori i comparabilitat (DAT-04)

- GEO001 anual 2015–2025: 1.068 seccions censals i correspondència secció–barri constant entre 2015 i 2025; 94 seccions tenen canvis topològics entre geometries dels extrems.
- En l'agregació a 73 barris, cinc tenen IoU < 95 % entre 2015 i 2025: el Besòs i el Maresme, la Barceloneta, Ciutat Meridiana, Vallbona i Vallvidrera, el Tibidabo i les Planes.
- GEO002: s'han verificat identificadors territorials, però no la vigència temporal efectiva de la geometria.
- Per a estadístiques agrupades per codis de barri, no aplicar redistribució espacial automàtica. Per als futurs mapes temporals, estudiar una cartografia comuna justificada; per a densitats i superposicions, comprovar sensibilitat als canvis geomètrics.
- **Estat:** diagnòstics DAT-04.1–DAT-04.4 completats; **harmonització cartogràfica operativa definitiva encara pendent**.

## 4. Decisions metodològiques que resten obertes, sense repetir el diagnòstic

1. Formalitzar a IND-01 les definicions, fórmules i univers de cada indicador, incloses les regles de numerador/denominador que requereixen comprovació final a D4.
2. Determinar quins indicadors del nucli es poden comparar conjuntament en una base compartida sense reduir-la automàticament als 62 barris de D2.
3. Verificar a l'anàlisi els efectes de la discontinuïtat educativa 2024–2025, els zeros de compravenda i les absències localitzades de D2.
4. Justificar cartografia comuna per als mapes finals i tractament de canvis geomètrics quan s'utilitzi superfície.
5. Mantenir les llicències de fonts marcades com a pendents a l'inventari fins a verificar-les documentalment; són 15 segons l'auditoria inicial.

## 5. Evidència i custòdia

- Documents de partida: `documentacio/decisions_metodologiques_DAT-01.md`, `documentacio/DAT-03_04_criteris_validesa_F001.md`, `documentacio/DAT-04_revisio_coherencia_territorial.md`.
- D2: DAT-03.5–DAT-03.8, resum i detall CSV a `metadades/`.
- D4: DAT-03.9; resum i discrepàncies CSV a `metadades/`, segons execució comunicada. **Aquest script i els dos CSV no consten al ZIP anterior i cal comprovar-ne l'estat a la còpia actual del projecte.**
- D3/D5/D6: notes de qualitat DAT-02 i revisió exploratòria documentada; algunes xifres de la revisió provenen d'anàlisis directes dels originals, no d'un pipeline addicional versionat. No presentar-les com a productes independents reproduïts per un script nou.
- No s'han alterat ni reescrit originals ni registres de procedència. Aquest document no és un resultat estadístic final ni conté índexs de gentrificació.

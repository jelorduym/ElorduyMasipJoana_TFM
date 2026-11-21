# DAT-02.5 - Validació cartogràfica dels AEB

## Fonts i abast

- Open Data BCN, conjunt `20170706-districtes-barris`.
- CSV específic dels AEB; SHP identificat com a 2014; JSON recent sense any al nom.
- Les dates internes dels arxius no acrediten la vigència oficial de les geometries.
- Es conserven els originals i les empremtes MD5 al registre de procedència.

## Validacions

- AEB a cada font: 233; identificadors coincidents: sí.
- Coincidència amb F001: 11 de 11 anys.
- Geometries vàlides, sense buits; sistema ETRS89 / UTM 31N (EPSG:25831).
- Diferència màxima de superfície entre WKT ETRS89 i WGS84 transformat: 0.0001 m2.
- Diferència acumulada CSV-JSON recent: 4842.11 m2.
- Solapament del CSV: 338.09 m2; del JSON: 0.08 m2; del SHP 2014: -0.00 m2.
- Superfície municipal de referència: 101.7022 km2.
- Municipi no cobert pels AEB recents: 850.66 m2; AEB fora del municipi: 830.62 m2.

## Contrast històric 2014-recent

- Diferència simètrica acumulada dels AEB: 3217877.76 m2 (3.1499% de la superfície sumada de 2014).
- Diferència entre les unions dels AEB: 2103601.39 m2.
- Diferències acumulades dins del territori compartit: 1114276.34 m2.
- Diferències acumulades fora del territori compartit: 2103601.42 m2.
- AEB amb diferències relatives superiors al 5%: 20.
- Les superfícies de diferència acumulada poden comptar dues vegades zones entre AEB.

## Decisió metodològica provisional

- Prioritzar el JSON recent com a geometria comuna de representació per a 2015-2025.
- La coincidència dels codis no demostra l'estabilitat històrica dels límits.
- No modificar les geometries ni redistribuir automàticament dades demogràfiques.
- Valorar una anàlisi de sensibilitat territorial sense fixar-ne ara el llindar.

## Pendent

- Confirmar documentalment la vigència de les cartografies.
- Definir i justificar l'anàlisi de sensibilitat territorial.

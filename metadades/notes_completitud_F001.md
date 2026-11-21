# DAT-02.6 - Completitud demogràfica F001

## Fonts i abast

- Open Data BCN: F001 (edat quinquennal) i F001-ALT (edat simple), 2015-2025.
- Diccionari `pad_dimensions`: SEXE=1 Dona; SEXE=2 Home.
- Graella teòrica anual: 233 AEB x 2 sexes x 21 grups d'edat (0-20).
- EDAT_Q=21 (No consta) s'examina per separat.

## Resultats

- Combinacions potencials: 107646.
- Combinacions observades: 105577.
- Combinacions absents: 2069 (1.92%).
- Absències a 90-94: 10; 95-99: 161; 100+: 1898.
- Combinacions absents també sense registre a F001-ALT: 2069 de 2069.
- Registres protegits (..): 4181; zeros explícits: 0.
- Protegits de 90 anys o més: 4151; 0-89: 27; No consta: 3.
- Les xifres anteriors compten registres/combinacions, no persones.

## Interpretació i decisions

- La coincidència de les absències entre fonts no demostra que siguin zeros.
- Les combinacions absents, els valors protegits i els zeros són situacions diferents.
- No s'imputen zeros ni es recuperen valors protegits automàticament.
- Les dades originals es conserven sense modificar.

## Pendent

- Confirmar documentalment el criteri oficial d'omissió de combinacions.
- Definir el tractament de supressions i absències a les agregacions.
- Avaluar la robustesa dels indicadors demogràfics.

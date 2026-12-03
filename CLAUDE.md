# Hinweise für Claude Code

Lies zuerst die `README.md`. Sie beschreibt Studie, Daten, Skripte, Fragestellungen und bisherige Ergebnisse.

## Arbeitsregeln

- Sprache: Kommentare und Ausgaben in **Deutsch**. Im R-Code nur ASCII verwenden (ae, oe, ue, ss), damit die Skripte unter Windows ohne Kodierungsprobleme öffnen.
- Methoden wie in der Vorlesung: Basis-R (`lm`, `aov`, `TukeyHSD`, `oneway.test`, `kruskal.test`, `cor.test`, `t.test`, `wilcox.test`). Zusätzliche Pakete nur, wenn nötig (bereits genutzt: `sandwich`, `lmtest`).
- Beim Einlesen gilt `na.strings = c("", "NA")` einlesen und mit `fuer_laengsschnitt_geeignet == 1` filtern.
- Messungen derselben Person sind abhängig: keine ANOVA über alle Zeilen. Einen Besuch auswählen, ANCOVA mit Ausgangswert oder ein Modell für Messwiederholung verwenden.
- Ergebnisse immer mit **Effekt + 95 %-Konfidenzintervall** berichten, nicht nur mit p-Werten. Voraussetzungen prüfen (QQ-Plot der Residuen, Residuen gegen angepasste Werte).
- Die Datenvorbereitung steht in `00_daten.R` (erzeugt `roh`, `d`, `basis` und `pruefe_residuen()`). Nur dort ändern, wenn die Datenvorbereitung angepasst werden muss.
- Neue Analysen in **eigenen, nummerierten Dateien** (`03_…R`, `04_…R`) anlegen. Sie beginnen mit `source("00_daten.R")`.
- Jedes Skript muss in einer frischen R-Sitzung ohne `.RData` von Anfang bis Ende laufen.
- Das Beispiel „ANOVA BMI nach Altersgruppe" stammt aus der Vorlesung. Für die Präsentation eine eigene Variable wählen.

## Termine

- Präsentation: 17. Dezember 2026

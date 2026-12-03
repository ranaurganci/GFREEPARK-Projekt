# GFREEPARK-Projekt

Statistik-Projekt im Kurs *Grundlagen der Statistik* (WiSe 2026/27):
**Glutenfreie Ernährung bei Parkinson – eine Auswertung von Längsschnittdaten.**

Präsentation: **17. Dezember 2026**

---

## Studie und Daten

- Zwei Gruppen: **glutenfreie Ernährung** (n = 30) und **gewohnte Ernährung / Kontrolle** (n = 27)
- **57 Personen**, insgesamt **284 Messungen** (eine Zeile = ein Besuch)
- Messzeitpunkte: Ausgangsuntersuchung (Besuch 1) und Folgeuntersuchungen nach 1,5, 6, 9 und 12 Monaten
- Hauptzielgröße: **MDS-UPDRS Teil III** (motorische Symptome; höher = stärkere Symptome)

| Datei | Inhalt |
|---|---|
| `Laengsschnittdaten.csv` | Hauptdaten, 285 Zeilen × 129 Variablen |
| `Zusatzdaten.csv` | Beck-Depression, neue Erkrankungen, Magen-Darm-Beschwerden u. a. |

### Wichtige Regeln für die Daten

1. **Filter:** Nur Zeilen mit `fuer_laengsschnitt_geeignet == 1` verwenden (→ 284 Messungen).
2. **Fehlende Werte:** Leere Felder und `"NA"` sind fehlende Werte (`na.strings = c("", "NA")`). **NA ist nicht 0.**
3. **Abhängigkeit:** Messungen derselben Person sind **nicht unabhängig**. Eine normale ANOVA über alle Zeilen ist deshalb falsch. Stattdessen: nur einen Besuch verwenden, eine ANCOVA mit Ausgangswert oder ein Modell für Messwiederholung.
4. Codes (z. B. `geschlecht_code`) sind keine Skalenniveaus. Ihre Bedeutung im Codebuch prüfen.

---

## R-Skripte

| Skript | Inhalt |
|---|---|
| `00_daten.R` | **Datenvorbereitung:** liest die Daten ein, wendet den Filter an, erzeugt `d` (284 Messungen) und `basis` (57 Personen, Besuch 1) sowie die Hilfsfunktion `pruefe_residuen()`. Wird von allen anderen Skripten geladen. |
| `gfreepark_start.R` | Erste Auswertung: fehlende Werte, Baseline-Tabelle, Verlauf über die Besuche, erste Auswertungen (t-Test, Wilcoxon, ANCOVA, Spearman), Zusatzdaten verknüpfen, ANOVA BMI nach Altersgruppe |
| `02_ancova_updrs.R` | **Hauptfrage:** ANCOVA `endwert ~ ausgangswert + gruppe` für MDS-UPDRS III nach 12 Monaten, mit adjustierten Mittelwerten, Prüfung gleicher Steigungen, Residuendiagnostik und robusten Standardfehlern (HC3) |
| `03_anova_updrs2_krankheitsdauer.R` | **ANOVA:** MDS-UPDRS II zu Studienbeginn nach Krankheitsdauer (Tertile: kurz, mittel, lang), mit Boxplot, Tukey, eta², Residuendiagnostik, Welch und Kruskal-Wallis |

**Starten:** Die Datei `GFREEPARK-Projekt.Rproj` doppelklicken. Dann ist das Arbeitsverzeichnis automatisch richtig, und die Skripte laufen ohne *Set Working Directory*.

Benötigte Pakete (einmalig): `install.packages(c("sandwich", "lmtest"))`

---

## Fragestellungen (Stand)

| | Frage | Methode | Status |
|---|---|---|---|
| **Hauptfrage** | Verändert eine glutenfreie Ernährung die motorischen Symptome (MDS-UPDRS III) nach 12 Monaten? | ANCOVA mit Ausgangswert | ✅ gerechnet |
| Ergänzung | Gleiche Frage über **alle** Besuche | Modell für Messwiederholung (gemischtes Modell) | ⬜ offen |
| Nebenfrage | Hängt die Gehgeschwindigkeit mit der Symptomschwere zusammen? (Besuch 1) | Spearman-Korrelation | ✅ gerechnet |
| Nebenfrage | Unterscheiden sich die motorischen Alltagserfahrungen (MDS-UPDRS Teil II) zwischen Personen mit kurzer, mittlerer und langer Krankheitsdauer? (Besuch 1) | ANOVA + Tukey | ✅ gerechnet |

## Bisherige Ergebnisse

- **Baseline:** Die Gruppen unterscheiden sich zu Studienbeginn in keinem Merkmal signifikant (alle p > 0,05).
- **Hauptfrage (ANCOVA):** Gruppenunterschied nach 12 Monaten **0,20 Punkte**, 95 %-KI **[−3,61; 4,01]**, p = 0,92 → **kein signifikanter Unterschied**. Adjustierte Mittelwerte: Kontrolle 20,44, glutenfrei 20,64.
  - Der Ausgangswert sagt den Endwert stark vorher (Steigung 0,85, p < 0,001).
  - Gleiche Steigungen: Interaktionstest p = 0,51 → additives Modell passt.
  - Residuen: Shapiro-Wilk p = 0,006 → nicht ganz normalverteilt, im Bericht mit QQ-Plot diskutieren.
- **Spearman (Besuch 1):** Gehgeschwindigkeit und MDS-UPDRS III, ρ = −0,33, p = 0,013 → stärkere Symptome gehen mit langsamerem Gehen einher.
- **ANOVA (Besuch 1):** MDS-UPDRS II nach Krankheitsdauer (Tertilgrenzen 4,74 und 7,87 Jahre, je n = 19, keine fehlenden Werte). Mittelwert (SD): kurz 6,47 (5,22), mittel 8,58 (5,09), lang 11,53 (4,83). F(2, 54) = 4,80, p = 0,012, eta² = 0,15.
  - Tukey: nur **lang − kurz** signifikant: **5,05 Punkte**, 95 %-KI **[1,10; 9,00]**, p = 0,009. Mittel − kurz: 2,11 [−1,84; 6,06], p = 0,41. Lang − mittel: 2,95 [−1,00; 6,90], p = 0,18.
  - Welch: p = 0,014; Kruskal-Wallis: p = 0,006 → gleiche Schlussfolgerung.
  - Residuen im QQ-Plot mit Abweichungen vor allem am unteren Rand; im Bericht diskutieren.

---

## Zusammenarbeit mit Git

1. **Vor dem Arbeiten:** im RStudio-Reiter *Git* auf **Pull** klicken.
2. Arbeiten, mit **Strg + S** speichern.
3. Geänderte Dateien bei *Staged* anhaken → **Commit** mit kurzer Nachricht → **Push**.
4. **Jede Frage in einer eigenen Datei** (`03_…R`, `04_…R`), damit nicht zwei Personen gleichzeitig dieselben Zeilen ändern.
5. `.RData` und `.Rhistory` werden nicht hochgeladen (siehe `.gitignore`).

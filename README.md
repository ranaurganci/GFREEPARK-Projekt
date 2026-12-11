# GFREEPARK-Projekt

Statistik-Projekt im Kurs *Grundlagen der Statistik* (WiSe 2026/27):
**Glutenfreie Ernährung bei Parkinson – eine Auswertung von Längsschnittdaten.**

Präsentation: **17. Dezember 2026**

---

## Studie und Daten

- Zwei Gruppen: **glutenfreie Ernährung** (n = 30) und **gewohnte Ernährung / Kontrolle** (n = 27)
- **57 Personen**, insgesamt **284 Messungen** (eine Zeile = ein Besuch)
- Messzeitpunkte: Besuche 1, 2, 4, 5, 6; laut Dokumentation 0 / 1,5 / 6 / 9 / 12 Monate, die Zuordnung ist laut Codebuch nicht abschließend geklärt
- Hauptzielgröße: **MDS-UPDRS Teil III** (motorische Symptome; höher = stärkere Symptome)

| Datei | Inhalt |
|---|---|
| `Laengsschnittdaten.csv` | Hauptdaten, 285 Zeilen × 129 Variablen |
| `Zusatzdaten.csv` | Beck-Depression, neue Erkrankungen, Magen-Darm-Beschwerden u. a. |

### Wichtige Regeln für die Daten

1. **Filter:** Nur Zeilen mit `fuer_laengsschnitt_geeignet == 1` verwenden (→ 284 Messungen). Der Filter entfernt eine doppelte Messung (TDU_036, Besuch 4); 56 Personen haben 5 Messungen, 1 Person hat 4.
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
| `04_mixed_model_lebensqualitaet.R` | **Explorativ:** gemischtes Modell (`nlme::lme`, alle Besuche) für PDQ-39, ergänzend Gewicht, Fettmasse und Muskelmasse, mit Verlaufsgrafik, Residuendiagnostik und Holm-Korrektur |
| `05_sensitivitaet_und_grafiken.R` | **Explorativ:** fehlende Werte, drei Modelle im Vergleich (Hauptmodell, zufällige Steigung, Besuch als Faktor), Grafiken für die Präsentation als PNG in `grafiken/` |

**Starten:** Die Datei `GFREEPARK-Projekt.Rproj` doppelklicken. Dann ist das Arbeitsverzeichnis automatisch richtig, und die Skripte laufen ohne *Set Working Directory*.

Benötigte Pakete (einmalig): `install.packages(c("sandwich", "lmtest"))`

---

## Fragestellungen (Stand)

| | Frage | Methode | Status |
|---|---|---|---|
| **Hauptfrage** | Verändert eine glutenfreie Ernährung die motorischen Symptome (MDS-UPDRS III) nach 12 Monaten? | ANCOVA mit Ausgangswert | ✅ gerechnet |
| Ergänzung (explorativ) | Verändert sich die Lebensqualität (PDQ-39) über 12 Monate in der glutenfreien Gruppe anders als in der Kontrollgruppe? (**alle** Besuche) | Gemischtes Modell (`lme`), Holm-Korrektur | ✅ gerechnet |
| Ergänzung | Hauptfrage (MDS-UPDRS III) über **alle** Besuche | Gemischtes Modell | ⬜ offen |
| Nebenfrage | Hängt die Gehgeschwindigkeit mit der Symptomschwere zusammen? (Besuch 1) | Spearman-Korrelation | ✅ gerechnet |
| Nebenfrage | Unterscheiden sich die motorischen Alltagserfahrungen (MDS-UPDRS Teil II) zwischen Personen mit kurzer, mittlerer und langer Krankheitsdauer? (Besuch 1) | ANOVA + Tukey | ✅ gerechnet |

## Bisherige Ergebnisse

- **Baseline:** Die Gruppen unterscheiden sich zu Studienbeginn in keinem Merkmal signifikant (alle p > 0,05). Nicht signifikant heißt aber nicht gleich (MDS-UPDRS III: Kontrolle 18,2 vs. glutenfrei 21,0; MoCA p = 0,051), deshalb ANCOVA mit Ausgangswert.
- **Hauptfrage (ANCOVA):** Gruppenunterschied nach 12 Monaten **0,20 Punkte**, 95 %-KI **[−3,61; 4,01]**, p = 0,92 → **kein signifikanter Unterschied**. Adjustierte Mittelwerte: Kontrolle 20,44, glutenfrei 20,64.
  - Der Ausgangswert sagt den Endwert stark vorher (Steigung 0,85, p < 0,001).
  - Gleiche Steigungen: Interaktionstest p = 0,51 → additives Modell passt.
  - Residuen: Shapiro-Wilk p = 0,006 → nicht ganz normalverteilt, im Bericht mit QQ-Plot diskutieren.
- **Spearman (Besuch 1):** Gehgeschwindigkeit und MDS-UPDRS III, ρ = −0,33, p = 0,013 → stärkere Symptome gehen mit langsamerem Gehen einher.
- **ANOVA (Besuch 1):** MDS-UPDRS II nach Krankheitsdauer (Tertilgrenzen 4,74 und 7,87 Jahre, je n = 19, keine fehlenden Werte). Mittelwert (SD): kurz 6,47 (5,22), mittel 8,58 (5,09), lang 11,53 (4,83). F(2, 54) = 4,80, p = 0,012, eta² = 0,15.
  - Tukey: nur **lang − kurz** signifikant: **5,05 Punkte**, 95 %-KI **[1,10; 9,00]**, p = 0,009. Mittel − kurz: 2,11 [−1,84; 6,06], p = 0,41. Lang − mittel: 2,95 [−1,00; 6,90], p = 0,18.
  - Welch: p = 0,014; Kruskal-Wallis: p = 0,006 → gleiche Schlussfolgerung.
  - Residuen im QQ-Plot mit Abweichungen vor allem am unteren Rand; im Bericht diskutieren.
- **Gemischtes Modell (explorativ, alle Besuche):** Unterschied der Veränderung über 12 Monate (glutenfrei minus Kontrolle), zufälliger Achsenabschnitt je Person:

  | Zielgröße | Unterschied | 95 %-KI | p roh | p Holm |
  |---|---|---|---|---|
  | PDQ-39 (Punkte) | −6,18 | [−10,79; −1,56] | 0,009 | 0,020 |
  | Gewicht (kg) | −2,01 | [−3,45; −0,58] | 0,006 | 0,020 |
  | Fettmasse (kg) | −2,96 | [−5,02; −0,90] | 0,005 | 0,020 |
  | Muskelmasse (kg) | 0,19 | [−0,83; 1,21] | 0,72 | 0,72 |

  - PDQ-39 ist ein Selbstbericht (höher = schlechter), die Teilnehmenden kennen ihre Ernährung (nur Untersuchende verblindet) → Erwartungseffekte möglich.
  - **Vorsicht, modellabhängig:** Mit zusätzlicher zufälliger Steigung je Person (`random = ~ monat | teilnehmerkennung`, Abschnitt 8 im Skript) bleiben die Schätzer ähnlich, die Intervalle werden aber breiter: PDQ-39 [−12,40; 0,14], p = 0,055; Gewicht p = 0,092; Fettmasse p = 0,023; Muskelmasse p = 0,67. Nach Holm ist dann **keiner** der vier Effekte signifikant.
  - **Auffälliger Messwert:** eine Person (glutenfrei, Monat 1,5) mit Fettmasse 47,8 kg und Muskelmasse 20,2 kg, an den anderen Besuchen 9–15 kg bzw. 38–39 kg. Vermutlich ein Messfehler (im Codebuch bzw. bei der Betreuung klären). Ohne diesen Wert: Fettmasse −2,28 kg [−3,72; −0,84], Muskelmasse −0,19 kg [−0,86; 0,48].
  - Fettmasse und Muskelmasse fehlen bei 11 bzw. 9 Personen zu Monat 0 bzw. 1,5; Muskelmasse zusätzlich einmal zu Monat 12.
  - Residuen: QQ-Plots mit schweren Rändern; die Zeit geht linear ein, der Verlauf der Kontrollgruppe beim PDQ-39 ist aber nicht linear.
- **Besuch als Faktor (explorativ, Skript 05):** setzt keine Zeitabstände voraus; Unterschied Besuch 6 gegen Besuch 1 (glutenfrei minus Kontrolle), p ohne Holm-Korrektur, LRT = Test der gesamten Interaktion Besuch × Gruppe.

  | Zielgröße | Unterschied | 95 %-KI | p | p LRT |
  |---|---|---|---|---|
  | PDQ-39 (Punkte) | −6,78 | [−12,18; −1,39] | 0,014 | 0,089 |
  | Gewicht (kg) | −2,10 | [−3,76; −0,43] | 0,014 | 0,023 |
  | Fettmasse (kg), ohne TDU_032 Besuch 2 | −2,24 | [−3,91; −0,57] | 0,009 | 0,008 |
  | Muskelmasse (kg), ohne TDU_032 Besuch 2 | −0,21 | [−1,00; 0,58] | 0,60 | 0,98 |

  - **Fettmasse:** ohne TDU_032 Besuch 2 in allen drei Modellen robust (mit diesem Wert im Faktor-Modell −2,22 [−4,63; 0,19], p = 0,071).
  - **PDQ-39 und Gewicht:** modellabhängig.
  - **Muskelmasse:** in keinem Modell ein Unterschied nachweisbar.

---

## Zusammenarbeit mit Git

1. **Vor dem Arbeiten:** im RStudio-Reiter *Git* auf **Pull** klicken.
2. Arbeiten, mit **Strg + S** speichern.
3. Geänderte Dateien bei *Staged* anhaken → **Commit** mit kurzer Nachricht → **Push**.
4. **Jede Frage in einer eigenen Datei** (`03_…R`, `04_…R`), damit nicht zwei Personen gleichzeitig dieselben Zeilen ändern.
5. `.RData` und `.Rhistory` werden nicht hochgeladen (siehe `.gitignore`).

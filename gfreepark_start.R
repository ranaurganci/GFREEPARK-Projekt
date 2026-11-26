## =====================================================================
## GFREEPARK - Erste Auswertung (Startskript)
## Glutenfreie Ernaehrung bei Parkinson: Laengsschnittdaten
## In RStudio: Session -> Set Working Directory -> To Source File Location
## =====================================================================

## 1) Daten einlesen ---------------------------------------------------
## Leere Felder und "NA" sind fehlende Werte (keine Nullen!)
roh <- read.csv("Laengsschnittdaten.csv", na.strings = c("", "NA"))
dim(roh)                                   # 285 Zeilen, 129 Variablen

## 2) Auswahlregel aus dem Codebuch anwenden ---------------------------
d <- subset(roh, fuer_laengsschnitt_geeignet == 1)
nrow(d)                                    # 284 Messungen
length(unique(d$teilnehmerkennung))        # 57 Personen

## Gruppen und Besuche als Faktoren
d$gruppe <- factor(d$ernaehrungsgruppe, levels = c(0, 1),
                   labels = c("Kontrolle", "Glutenfrei"))
d$besuch <- factor(d$besuchsnummer)

## Wie viele Messungen pro Besuch und Gruppe?
table(d$besuch, d$gruppe)

## 3) Fehlende Werte pruefen -------------------------------------------
ziel <- c("mds_updrs_teil_3", "moca_punktwert", "gehgeschwindigkeit_bevorzugt",
          "schrittlaenge_bevorzugt", "tug_dauer", "pdq39_rohsumme",
          "koerpermasseindex_bmi")
colSums(is.na(d[, ziel]))

## 4) Baseline-Tabelle: jede Person nur EINMAL (Besuch 1) ---------------
basis <- subset(d, besuchsnummer == 1)
nrow(basis)                                # 57 Personen

merkmale <- c("alter_jahre", "krankheitsdauer_jahre", "koerpermasseindex_bmi",
              "levodopa_aequivalenzdosis", "mds_updrs_teil_3", "moca_punktwert",
              "gehgeschwindigkeit_bevorzugt")
baseline <- t(sapply(merkmale, function(v) {
  x0 <- basis[basis$gruppe == "Kontrolle", v]
  x1 <- basis[basis$gruppe == "Glutenfrei", v]
  c(Kontrolle_MW  = mean(x0, na.rm = TRUE), Kontrolle_SD  = sd(x0, na.rm = TRUE),
    Glutenfrei_MW = mean(x1, na.rm = TRUE), Glutenfrei_SD = sd(x1, na.rm = TRUE),
    p_Wilcoxon = wilcox.test(x0, x1, exact = FALSE)$p.value)
}))
round(baseline, 3)
table(basis$gruppe)                        # n je Gruppe

## 5) Verlauf ueber die Besuche (Mittelwert je Besuch und Gruppe) --------
verlauf <- aggregate(mds_updrs_teil_3 ~ besuchsnummer + gruppe, data = d, FUN = mean)
verlauf

interaction.plot(d$besuchsnummer, d$gruppe, d$mds_updrs_teil_3,
                 fun = function(x) mean(x, na.rm = TRUE),
                 xlab = "Besuchsnummer", ylab = "MDS-UPDRS III (Mittelwert)",
                 trace.label = "Gruppe", col = c("#d9822b", "#2b5c8a"), lwd = 2)

## 6) Aenderung pro Person: letzter Besuch (6) minus Besuch 1 ------------
## So hat jede Person genau EINEN Wert -> unabhaengige Beobachtungen
ende <- subset(d, besuchsnummer == 6)
aenderung <- merge(basis[, c("teilnehmerkennung", "gruppe", "mds_updrs_teil_3")],
                   ende[,  c("teilnehmerkennung", "mds_updrs_teil_3")],
                   by = "teilnehmerkennung", suffixes = c("_b1", "_b6"))
aenderung$delta <- aenderung$mds_updrs_teil_3_b6 - aenderung$mds_updrs_teil_3_b1
nrow(aenderung)                            # Personen mit beiden Besuchen

boxplot(delta ~ gruppe, data = aenderung, col = c("#e8c29a", "#9fb8d0"),
        ylab = "Aenderung MDS-UPDRS III (Besuch 6 - Besuch 1)", xlab = "")
abline(h = 0, lty = 2)

## Gruppenvergleich der Aenderung
t.test(delta ~ gruppe, data = aenderung)               # Welch-t-Test
wilcox.test(delta ~ gruppe, data = aenderung, exact = FALSE)

## ANCOVA: Aenderung ~ Gruppe, adjustiert fuer den Ausgangswert
ancova <- lm(delta ~ gruppe + mds_updrs_teil_3_b1, data = aenderung)
summary(ancova)
confint(ancova)

## Residuen pruefen
par(mfrow = c(1, 2))
qqnorm(resid(ancova)); qqline(resid(ancova), col = "red")
plot(fitted(ancova), resid(ancova), xlab = "Angepasste Werte", ylab = "Residuen")
abline(h = 0, col = "red")
par(mfrow = c(1, 1))

## 7) Spearman-Korrelation zu Studienbeginn ----------------------------
cor.test(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt,
         method = "spearman", exact = FALSE)
plot(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt, pch = 19,
     col = ifelse(basis$gruppe == "Glutenfrei", "#2b5c8a", "#d9822b"),
     xlab = "MDS-UPDRS III", ylab = "Gehgeschwindigkeit (m/s)")

## 8) Zusatzdaten verknuepfen (Beck-Depression, Ereignisse) -------------
## Zusatzdaten.csv muss im selben Ordner liegen.
## Schluessel: Person + Messzeitpunkt. mds_updrs_teil_3 gibt es schon in d.
zus <- read.csv("Zusatzdaten.csv", na.strings = c("", "NA"))
zus$mds_updrs_teil_3 <- NULL
dz <- merge(d, zus, by = c("teilnehmerkennung", "messzeitpunkt"), all.x = TRUE)
dim(dz)                                    # 284 Messungen, 136 Variablen
colSums(is.na(dz[, c("beck_depressionspunktwert", "magen_darm_beschwerden_code")]))

## 9) ANOVA: BMI nach Altersgruppe zu Studienbeginn (wie 03_ANOVA) -------
## Nur Besuch 1 -> jede Person einmal -> unabhaengige Beobachtungen
basis$altersgruppe <- cut(basis$alter_jahre, breaks = c(-Inf, 60, 70, Inf),
                          right = FALSE,
                          labels = c("Unter 60", "60 bis unter 70", "Ab 70"))
table(basis$altersgruppe)

## Beschreibung je Gruppe
aggregate(koerpermasseindex_bmi ~ altersgruppe, data = basis,
          FUN = function(x) c(MW = mean(x), SD = sd(x), n = length(x)))

boxplot(koerpermasseindex_bmi ~ altersgruppe, data = basis,
        col = c("#9fb8d0", "#e8c29a", "#d8a7b1"),
        xlab = "Alter in Jahren", ylab = "BMI (kg/m^2)")

## H0: Die drei mittleren BMI-Werte sind gleich
modell_alter <- aov(koerpermasseindex_bmi ~ altersgruppe, data = basis)
summary(modell_alter)                      # F-Wert, df, p-Wert

## Welche Gruppen unterscheiden sich? (Tukey)
TukeyHSD(modell_alter)

## Effektstaerke eta^2 = SS zwischen / SS gesamt
ss <- summary(modell_alter)[[1]][["Sum Sq"]]
ss[1] / sum(ss)

## Voraussetzungen pruefen: Residuen
par(mfrow = c(1, 2))
qqnorm(resid(modell_alter)); qqline(resid(modell_alter), col = "red")
plot(fitted(modell_alter), resid(modell_alter),
     xlab = "Angepasster Gruppenmittelwert", ylab = "Residuen")
abline(h = 0, col = "red")
par(mfrow = c(1, 1))

## Ergaenzend: Welch (ohne Annahme gleicher Varianzen) und Kruskal-Wallis
oneway.test(koerpermasseindex_bmi ~ altersgruppe, data = basis, var.equal = FALSE)
kruskal.test(koerpermasseindex_bmi ~ altersgruppe, data = basis)

## =====================================================================
## GFREEPARK - Hauptfrage (ANCOVA)
## Veraendert eine glutenfreie Ernaehrung die motorischen Symptome
## (MDS-UPDRS III) nach 12 Monaten im Vergleich zur Kontrollgruppe?
## Modell wie in der Vorlesung: endwert ~ ausgangswert + gruppe
## =====================================================================

## 0) Daten vorbereiten (Startskript ausfuehren) -------------------------
source("gfreepark_start.R")       # erzeugt d (284 Messungen) und basis (57 Personen)
graphics.off()                    # Grafiken aus dem Startskript schliessen

## 1) Analysedatensatz: eine Zeile pro Person ----------------------------
## Ausgangswert = Besuch 1, Endwert = Besuch 6 (12 Monate)
start12 <- subset(d, besuchsnummer == 1, c(teilnehmerkennung, gruppe, mds_updrs_teil_3))
ende12  <- subset(d, besuchsnummer == 6, c(teilnehmerkennung, mds_updrs_teil_3))
names(start12)[3] <- "ausgangswert"
names(ende12)[2]  <- "endwert"
anc <- merge(start12, ende12, by = "teilnehmerkennung", all.x = TRUE)

## 2) Fehlende Werte: Wer hat keinen Endwert? ----------------------------
table(Gruppe = anc$gruppe, Endwert_fehlt = is.na(anc$endwert))
anc <- subset(anc, !is.na(ausgangswert) & !is.na(endwert))
table(anc$gruppe)                 # Personen in der Analyse

## 3) Beschreibung je Gruppe ---------------------------------------------
beschreibung <- aggregate(cbind(ausgangswert, endwert) ~ gruppe, data = anc,
                          FUN = function(x) round(mean(x), 2))
beschreibung$aenderung <- beschreibung$endwert - beschreibung$ausgangswert
beschreibung

## 4) Grafik: Ausgangswert gegen Endwert (wie Folie 9) -------------------
farben <- c(Kontrolle = "#d9822b", Glutenfrei = "#2b5c8a")
plot(anc$ausgangswert, anc$endwert, pch = 19,
     col = farben[as.character(anc$gruppe)],
     xlab = "MDS-UPDRS III Ausgangswert (Besuch 1)",
     ylab = "MDS-UPDRS III nach 12 Monaten")
abline(0, 1, lty = 3, col = "grey50")                 # keine Veraenderung

## 5) ANCOVA ---------------------------------------------------------------
ancova <- lm(endwert ~ ausgangswert + gruppe, data = anc)
summary(ancova)
confint(ancova)                   # Zeile "gruppeGlutenfrei" = Gruppenunterschied

## Parallele Geraden je Gruppe in die Grafik
b <- coef(ancova)
abline(b[1], b[2], col = farben["Kontrolle"], lwd = 2)
abline(b[1] + b[3], b[2], col = farben["Glutenfrei"], lwd = 2)
legend("topleft", names(farben), col = farben, pch = 19, lwd = 2, bty = "n")

## Adjustierte Mittelwerte: beide Gruppen beim mittleren Ausgangswert
neu <- data.frame(ausgangswert = mean(anc$ausgangswert),
                  gruppe = factor(c("Kontrolle", "Glutenfrei"), levels = levels(anc$gruppe)))
cbind(neu, adjustierter_Mittelwert = round(predict(ancova, neu), 2))

## 6) Annahme gleicher Steigungen pruefen (Interaktion, Folie 20) --------
ancova_inter <- lm(endwert ~ ausgangswert * gruppe, data = anc)
anova(ancova, ancova_inter)       # grosser p-Wert: kein Hinweis auf ungleiche Steigungen

## 7) Residuen pruefen -----------------------------------------------------
par(mfrow = c(1, 2))
qqnorm(resid(ancova), main = "QQ-Plot der Residuen"); qqline(resid(ancova), col = "red")
plot(fitted(ancova), resid(ancova), xlab = "Angepasste Werte", ylab = "Residuen",
     main = "Residuen vs. angepasste Werte"); abline(h = 0, col = "red")
par(mfrow = c(1, 1))
shapiro.test(resid(ancova))

## 8) Sensitivitaet: robuste Standardfehler (HC3), falls Pakete installiert
## Einmalig installieren: install.packages(c("sandwich", "lmtest"))
if (requireNamespace("sandwich", quietly = TRUE) && requireNamespace("lmtest", quietly = TRUE)) {
  print(lmtest::coeftest(ancova, vcov = sandwich::vcovHC(ancova, type = "HC3")))
}
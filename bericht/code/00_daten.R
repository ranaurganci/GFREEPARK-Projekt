## =====================================================================
## GFREEPARK - Daten vorbereiten und Hilfsfunktionen
## Wird von allen Analyseskripten geladen (gfreepark_start.R, 02_..., 03_..., 04_..., 05_...).
## =====================================================================

## Leere Felder und "NA" sind fehlende Werte (keine Nullen!)
roh <- read.csv("Laengsschnittdaten.csv", na.strings = c("", "NA"))

## Auswahlregel aus dem Codebuch
d <- subset(roh, fuer_laengsschnitt_geeignet == 1)

## Gruppen und Besuche als Faktoren
d$gruppe <- factor(d$ernaehrungsgruppe, levels = c(0, 1),
                   labels = c("Kontrolle", "Glutenfrei"))
d$besuch <- factor(d$besuchsnummer)

## Studienbeginn: jede Person nur einmal (Besuch 1)
basis <- subset(d, besuchsnummer == 1)

## Residuen pruefen: QQ-Plot und Residuen gegen angepasste Werte
pruefe_residuen <- function(modell, titel_qq = "Normal Q-Q Plot",
                            titel_res = "", xlab = "Angepasste Werte") {
  alt <- par(mfrow = c(1, 2)); on.exit(par(alt))
  qqnorm(resid(modell), main = titel_qq); qqline(resid(modell), col = "red")
  plot(fitted(modell), resid(modell), xlab = xlab, ylab = "Residuen", main = titel_res)
  abline(h = 0, col = "red")
}

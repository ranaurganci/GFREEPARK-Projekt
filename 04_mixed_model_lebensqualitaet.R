## =====================================================================
## GFREEPARK - Gemischtes Modell: Lebensqualitaet (PDQ-39)
## Veraendert sich die Lebensqualitaet (PDQ-39) ueber 12 Monate in der
## glutenfreien Gruppe anders als in der Kontrollgruppe?
##
## EXPLORATIVE ANALYSE. Der PDQ-39 ist ein Selbstbericht, und die Studie
## war nicht verblindet: Erwartungseffekte sind moeglich.
## Hoehere PDQ-39-Werte bedeuten eine schlechtere Lebensqualitaet.
## =====================================================================

## 0) Daten vorbereiten --------------------------------------------------
source("00_daten.R")              # erzeugt d (284 Messungen)
library(nlme)                     # bei R dabei

## 1) Zeitvariable in Monaten --------------------------------------------
## Besuch 1 = 0, 2 = 1,5, 4 = 6, 5 = 9, 6 = 12 Monate
monate <- c("1" = 0, "2" = 1.5, "4" = 6, "5" = 9, "6" = 12)
d$monat <- unname(monate[as.character(d$besuchsnummer)])
stopifnot(!anyNA(d$monat))        # Abbruch bei unbekannter Besuchsnummer

## 2) Fehlende Werte je Besuch und Gruppe --------------------------------
cat("Vorhandene Zeilen je Monat und Gruppe:\n")
print(table(Monat = d$monat, Gruppe = d$gruppe))
cat("Fehlende PDQ-39-Werte in diesen Zeilen:\n")
print(with(d, tapply(is.na(pdq39_rohsumme), list(Monat = monat, Gruppe = gruppe), sum)))

## 3) Mittelwerte je Besuch und Gruppe und Verlaufsgrafik ----------------
mittel <- with(d, tapply(pdq39_rohsumme, list(Monat = monat, Gruppe = gruppe),
                         mean, na.rm = TRUE))
round(mittel, 2)

farben <- c("#d9822b", "#2b5c8a")          # Kontrolle, Glutenfrei
zeit <- as.numeric(rownames(mittel))
matplot(zeit, mittel, type = "b", pch = 19, lty = 1, lwd = 2, col = farben,
        xaxt = "n", xlab = "Monat", ylab = "PDQ-39 Rohsumme (Mittelwert)")
axis(1, at = zeit)
legend("topright", colnames(mittel), col = farben, pch = 19, lwd = 2, bty = "n")

## 4) Gemischtes Modell: zufaelliger Achsenabschnitt je Person -----------
modell_pdq <- lme(pdq39_rohsumme ~ monat * gruppe, random = ~ 1 | teilnehmerkennung,
                  data = d, na.action = na.omit)
summary(modell_pdq)

## Interaktion x 12 = Unterschied der Veraenderung ueber 12 Monate
## (glutenfrei minus Kontrolle), mit 95-%-Konfidenzintervall
unterschied_12 <- function(modell) {
  term <- "monat:gruppeGlutenfrei"
  ki <- intervals(modell, which = "fixed")$fixed[term, ] * 12
  data.frame(Unterschied = ki[["est."]], KI_unten = ki[["lower"]],
             KI_oben = ki[["upper"]], p = summary(modell)$tTable[term, "p-value"])
}
ergebnis_pdq <- unterschied_12(modell_pdq)
round(ergebnis_pdq, 4)

## 5) Residuen pruefen -----------------------------------------------------
pruefe_residuen(modell_pdq, "QQ-Plot: PDQ-39", "Residuen vs. angepasste Werte")

## 6) Koerperzusammensetzung (ergaenzender Befund) -----------------------
## Dasselbe Modell fuer Gewicht, Fettmasse und Muskelmasse
koerper <- c(Gewicht = "gewicht_kg", Fettmasse = "fettmasse",
             Muskelmasse = "muskelmasse")
cat("Fehlende Werte je Monat und Gruppe:\n")
for (v in koerper) {
  cat(v, "\n")
  print(tapply(is.na(d[[v]]), list(Monat = d$monat, Gruppe = d$gruppe), sum))
}

modelle <- lapply(koerper, function(v) {
  lme(reformulate("monat * gruppe", response = v), random = ~ 1 | teilnehmerkennung,
      data = d, na.action = na.omit)
})
for (n in names(modelle)) {
  pruefe_residuen(modelle[[n]], paste("QQ-Plot:", n), "Residuen vs. angepasste Werte")
}

tabelle_koerper <- do.call(rbind, lapply(modelle, unterschied_12))
cat("Unterschied der Veraenderung ueber 12 Monate (glutenfrei minus Kontrolle, kg):\n")
round(tabelle_koerper, 4)

## 7) Holm-Korrektur ueber die vier Interaktions-p-Werte -----------------
alle <- rbind("PDQ-39" = ergebnis_pdq, tabelle_koerper)
alle$p_holm <- p.adjust(alle$p, method = "holm")
names(alle)[names(alle) == "p"] <- "p_roh"
round(alle, 4)

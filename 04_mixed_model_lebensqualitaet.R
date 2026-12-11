## =====================================================================
## GFREEPARK - Gemischtes Modell: Lebensqualitaet (PDQ-39)
## Veraendert sich die Lebensqualitaet (PDQ-39) ueber 12 Monate in der
## glutenfreien Gruppe anders als in der Kontrollgruppe?
##
## EXPLORATIVE ANALYSE. Der PDQ-39 ist ein Selbstbericht, und die
## Teilnehmenden kennen ihre Ernaehrung (nur Untersuchende verblindet):
## Erwartungseffekte sind moeglich.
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

## 8) Sensitivitaet 1: zufaellige Steigung je Person ---------------------
## Jede Person darf zusaetzlich einen eigenen Zeitverlauf haben.
zielgroessen <- c("PDQ-39" = "pdq39_rohsumme", koerper)

## do.call schreibt die fertige Formel in den Modellaufruf; das braucht anova()
passe_an <- function(v, zufall) {
  do.call("lme", list(fixed = reformulate("monat * gruppe", response = v),
                      data = quote(d), random = zufall,
                      na.action = quote(na.omit),
                      control = lmeControl(opt = "optim")))
}
modelle_basis    <- lapply(zielgroessen, passe_an, zufall = ~ 1 | teilnehmerkennung)
modelle_steigung <- lapply(zielgroessen, passe_an, zufall = ~ monat | teilnehmerkennung)

## Modellvergleich: nur Achsenabschnitt gegen Achsenabschnitt + Steigung
## (gleiche feste Effekte, daher mit REML vergleichbar)
for (n in names(modelle_basis)) {
  cat("\nModellvergleich:", n, "\n")
  print(anova(modelle_basis[[n]], modelle_steigung[[n]]))
}

for (n in names(modelle_steigung)) {
  pruefe_residuen(modelle_steigung[[n]], paste("QQ-Plot (Steigung):", n),
                  "Residuen vs. angepasste Werte")
}

alle_steigung <- do.call(rbind, lapply(modelle_steigung, unterschied_12))
alle_steigung$p_holm <- p.adjust(alle_steigung$p, method = "holm")
names(alle_steigung)[names(alle_steigung) == "p"] <- "p_roh"
cat("\nZufaellige Steigung, Unterschied der Veraenderung ueber 12 Monate:\n")
round(alle_steigung, 4)

## 9) Sensitivitaet 2: ohne den unplausiblen Wert ------------------------
## TDU_032, Monat 1,5: Fettmasse 47,8 kg und Muskelmasse 20,2 kg, an den
## anderen Besuchen 9 bis 15 kg bzw. 38 bis 39 kg.
## Die Daten bleiben unveraendert; die Zeile wird nur hier ausgeschlossen.
unplausibel <- d$teilnehmerkennung == "TDU_032" & d$monat == 1.5
stopifnot(sum(unplausibel) == 1)  # genau eine Messung
d_ohne <- d[!unplausibel, ]

ohne_wert <- function(v, zufall) {
  m <- lme(reformulate("monat * gruppe", response = v), random = zufall,
           data = d_ohne, na.action = na.omit,
           control = lmeControl(opt = "optim"))
  unterschied_12(m)
}
varianten <- list("Achsenabschnitt" = ~ 1 | teilnehmerkennung,
                  "Steigung"        = ~ monat | teilnehmerkennung)
tabelle_ohne <- do.call(rbind, lapply(names(varianten), function(modellart) {
  do.call(rbind, lapply(c("Fettmasse", "Muskelmasse"), function(n) {
    cbind(Zielgroesse = n, Modell = modellart,
          ohne_wert(koerper[[n]], varianten[[modellart]]))
  }))
}))
cat("\nOhne TDU_032 im Monat 1,5 (Unterschied ueber 12 Monate, kg):\n")
print(format(tabelle_ohne, digits = 3), row.names = FALSE)

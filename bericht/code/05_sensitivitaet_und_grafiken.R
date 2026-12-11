## =====================================================================
## GFREEPARK - Sensitivitaetsanalyse und Grafiken fuer die Praesentation
##
## Hintergrund: Laut Codebuch ist besuchsnummer eine geordnete Nummer und
## kein Monatswert. Die Zuordnung zu 0; 1,5; 6; 9; 12 Monaten ist nicht
## abschliessend geklaert. Deshalb zusaetzlich ein Modell mit dem Besuch
## als Faktor, das keine Zeitabstaende voraussetzt.
##
## EXPLORATIV. Die Datendateien werden nicht veraendert.
## Grafiken werden als PNG im Ordner grafiken/ gespeichert.
## Umlaute in Grafiken stehen als \u-Codes, damit der Code ASCII bleibt.
## =====================================================================

## 0) Daten vorbereiten --------------------------------------------------
source("00_daten.R")              # erzeugt roh, d, basis
library(nlme)

## 1) Fehlende Werte -----------------------------------------------------
variablen <- c("mds_updrs_teil_2", "mds_updrs_teil_3", "pdq39_rohsumme",
               "gewicht_kg", "fettmasse", "muskelmasse",
               "gehgeschwindigkeit_bevorzugt")
cat("Fehlende Werte je Besuch (in den vorhandenen Zeilen):\n")
print(sapply(variablen, function(v) tapply(is.na(d[[v]]), d$besuch, sum)))

cat("\nFettmasse fehlend je Besuch und Gruppe:\n")
print(addmargins(tapply(is.na(d$fettmasse), list(Besuch = d$besuch, Gruppe = d$gruppe),
                        sum), 2))

## nur die Originalspalten, ohne die in 00_daten.R erzeugten Faktoren
anteil_fehlend <- mean(is.na(d[, names(roh)]))
cat("\nAnteil fehlender Zellen in d:", round(100 * anteil_fehlend, 1), "%\n")

## 2) Drei Modelle je Zielgroesse ----------------------------------------
## Zeit in Monaten laut Dokumentation (Zuordnung nicht abschliessend geklaert)
monate <- c("1" = 0, "2" = 1.5, "4" = 6, "5" = 9, "6" = 12)
d$monat <- unname(monate[as.character(d$besuchsnummer)])
stopifnot(!anyNA(d$monat))

## Sensitivitaet: unplausibler Wert (TDU_032, Besuch 2) nur hier ausschliessen
unplausibel <- d$teilnehmerkennung == "TDU_032" & d$besuchsnummer == 2
stopifnot(sum(unplausibel) == 1)
d_ohne <- d[!unplausibel, ]

## do.call schreibt die fertige Formel in den Aufruf; das braucht anova()
passe_an <- function(fest, daten, zufall = ~ 1 | teilnehmerkennung,
                     methode = "REML") {
  do.call("lme", list(fixed = fest, data = daten, random = zufall,
                      method = methode, na.action = na.omit,
                      control = lmeControl(opt = "optim")))
}

## Unterschied der Veraenderung (glutenfrei minus Kontrolle) mit 95-%-KI
zeile <- function(modell, term, faktor) {
  ki <- intervals(modell, which = "fixed")$fixed[term, ] * faktor
  data.frame(Unterschied = ki[["est."]], KI_unten = ki[["lower"]],
             KI_oben = ki[["upper"]], p = summary(modell)$tTable[term, "p-value"])
}

drei_modelle <- function(v, daten) {
  f_monat   <- reformulate("monat * gruppe", response = v)
  f_besuch  <- reformulate("besuch * gruppe", response = v)
  f_additiv <- reformulate("besuch + gruppe", response = v)

  haupt    <- passe_an(f_monat, daten)
  steigung <- passe_an(f_monat, daten, zufall = ~ monat | teilnehmerkennung)
  faktor   <- passe_an(f_besuch, daten)

  ## Likelihood-Quotienten-Test der gesamten Interaktion (ML)
  lrt <- anova(passe_an(f_additiv, daten, methode = "ML"),
               passe_an(f_besuch, daten, methode = "ML"))

  tabelle <- rbind(
    cbind(Modell = "Haupt",    zeile(haupt, "monat:gruppeGlutenfrei", 12)),
    cbind(Modell = "Steigung", zeile(steigung, "monat:gruppeGlutenfrei", 12)),
    cbind(Modell = "Faktor",   zeile(faktor, "besuch6:gruppeGlutenfrei", 1)))
  tabelle$LRT_p <- c(NA, NA, lrt[["p-value"]][2])
  list(tabelle = tabelle, faktor = faktor)
}

varianten <- list(
  list(name = "PDQ-39",      v = "pdq39_rohsumme", daten = d,      satz = "alle"),
  list(name = "Gewicht",     v = "gewicht_kg",     daten = d,      satz = "alle"),
  list(name = "Fettmasse",   v = "fettmasse",      daten = d,      satz = "alle"),
  list(name = "Fettmasse",   v = "fettmasse",      daten = d_ohne, satz = "ohne TDU_032 B2"),
  list(name = "Muskelmasse", v = "muskelmasse",    daten = d,      satz = "alle"),
  list(name = "Muskelmasse", v = "muskelmasse",    daten = d_ohne, satz = "ohne TDU_032 B2"))

ergebnisse <- lapply(varianten, function(x) drei_modelle(x$v, x$daten))
gesamt <- do.call(rbind, Map(function(x, e) {
  cbind(Zielgroesse = x$name, Daten = x$satz, e$tabelle)
}, varianten, ergebnisse))

cat("\nUnterschied der Veraenderung, glutenfrei minus Kontrolle\n")
cat("(Haupt und Steigung: nach 12 Monaten; Faktor: Besuch 6 gegen Besuch 1)\n")
ausgabe <- gesamt
ausgabe[c("Unterschied", "KI_unten", "KI_oben")] <-
  round(ausgabe[c("Unterschied", "KI_unten", "KI_oben")], 2)
ausgabe$p     <- signif(ausgabe$p, 2)
ausgabe$LRT_p <- signif(ausgabe$LRT_p, 2)
print(ausgabe, row.names = FALSE)

## 3) Residuen der Faktor-Modelle pruefen --------------------------------
for (i in seq_along(varianten)) {
  pruefe_residuen(ergebnisse[[i]]$faktor,
                  paste0("QQ-Plot: ", varianten[[i]]$name, " (", varianten[[i]]$satz, ")"),
                  "Residuen vs. angepasste Werte")
}

## 4) Grafiken -----------------------------------------------------------
dir.create("grafiken", showWarnings = FALSE)
farben <- c(Kontrolle = "#C9762B", Glutenfrei = "#2B5C8A")
besuche <- levels(d$besuch)

bild <- function(datei, breite = 1600, hoehe = 1100) {
  png(file.path("grafiken", datei), width = breite, height = hoehe,
      res = 200, type = "cairo")
}

## Mittelwert +- SE je Besuch und Gruppe als Verlauf
verlauf_plot <- function(daten, y, ylab, titel, null_linie = FALSE) {
  gr <- list(daten$besuch, daten$gruppe)
  mw <- tapply(daten[[y]], gr, mean, na.rm = TRUE)
  se <- tapply(daten[[y]], gr, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))))
  x <- seq_along(besuche)
  plot(NA, xlim = c(0.8, length(besuche) + 0.2), ylim = range(mw - se, mw + se),
       xaxt = "n", xlab = "Besuchsnummer", ylab = ylab, main = titel)
  axis(1, at = x, labels = besuche)
  if (null_linie) abline(h = 0, lty = 3, col = "grey50")
  for (i in 1:2) {
    xi <- x + c(-0.05, 0.05)[i]
    hat_se <- se[, i] > 0         # Besuch 1 der Aenderung hat keine Streuung
    arrows(xi[hat_se], (mw - se)[hat_se, i], xi[hat_se], (mw + se)[hat_se, i],
           angle = 90, code = 3, length = 0.04, col = farben[i])
    lines(xi, mw[, i], type = "b", pch = 19, lwd = 2, col = farben[i])
  }
  legend("topleft", names(farben), col = farben, pch = 19, lwd = 2, bty = "n")
}

## Aenderung jeder Person gegenueber Besuch 1
aenderung_zu_b1 <- function(daten, v) {
  start <- daten[daten$besuchsnummer == 1, c("teilnehmerkennung", v)]
  daten$delta <- daten[[v]] - start[[v]][match(daten$teilnehmerkennung,
                                               start$teilnehmerkennung)]
  daten[!is.na(daten$delta), ]
}

## 4a) ANCOVA: Besuch 1 gegen Besuch 6
anc <- merge(d[d$besuchsnummer == 1, c("teilnehmerkennung", "gruppe", "mds_updrs_teil_3")],
             d[d$besuchsnummer == 6, c("teilnehmerkennung", "mds_updrs_teil_3")],
             by = "teilnehmerkennung", suffixes = c("_b1", "_b6"))
anc <- anc[complete.cases(anc), ]
m_anc <- lm(mds_updrs_teil_3_b6 ~ mds_updrs_teil_3_b1 + gruppe, data = anc)
b <- coef(m_anc)
bild("ancova.png")
plot(anc$mds_updrs_teil_3_b1, anc$mds_updrs_teil_3_b6, pch = 19,
     col = farben[as.character(anc$gruppe)],
     xlab = "MDS-UPDRS III bei Besuch 1", ylab = "MDS-UPDRS III bei Besuch 6",
     main = "ANCOVA: Endwert nach Ausgangswert und Gruppe")
abline(b[["(Intercept)"]], b[["mds_updrs_teil_3_b1"]], col = farben[1], lwd = 2)
abline(b[["(Intercept)"]] + b[["gruppeGlutenfrei"]], b[["mds_updrs_teil_3_b1"]],
       col = farben[2], lwd = 2)
legend("topleft", names(farben), col = farben, pch = 19, lwd = 2, bty = "n")
dev.off()

## 4b) PDQ-39 im Verlauf
bild("pdq39_verlauf.png")
verlauf_plot(d, "pdq39_rohsumme", "PDQ-39 Rohsumme (Mittelwert \u00b1 SE)",
             "Lebensqualit\u00e4t (h\u00f6her = schlechter)")
dev.off()

## 4c) Aenderung von Gewicht und Fettmasse
bild("gewicht_aenderung.png")
verlauf_plot(aenderung_zu_b1(d, "gewicht_kg"), "delta",
             "\u00c4nderung zu Besuch 1 in kg (Mittelwert \u00b1 SE)",
             "K\u00f6rpergewicht", null_linie = TRUE)
dev.off()

fett <- aenderung_zu_b1(d_ohne, "fettmasse")
bild("fett_aenderung.png")
verlauf_plot(fett, "delta", "\u00c4nderung zu Besuch 1 in kg (Mittelwert \u00b1 SE)",
             "Fettmasse (ohne TDU_032 Besuch 2)", null_linie = TRUE)
mtext(paste("Nur Personen mit Wert bei Besuch 1: n =",
            length(unique(fett$teilnehmerkennung))), side = 3, line = 0.2, cex = 0.8)
dev.off()

## 4d) Der auffaellige Wert: alle Personen grau, TDU_032 rot
bild("tdu032.png", breite = 2000, hoehe = 1000)
par(mfrow = c(1, 2))
for (v in c("fettmasse", "muskelmasse")) {
  titel <- if (v == "fettmasse") "Fettmasse" else "Muskelmasse"
  bereich <- range(d[[v]], na.rm = TRUE)
  bereich[2] <- bereich[2] + 0.25 * diff(bereich)   # Platz fuer die Legende
  plot(NA, xlim = c(1, length(besuche)), ylim = bereich,
       xaxt = "n", xlab = "Besuchsnummer", ylab = paste(titel, "in kg"), main = titel)
  axis(1, at = seq_along(besuche), labels = besuche)
  for (person in split(d, d$teilnehmerkennung)) {
    lines(match(person$besuch, besuche), person[[v]], col = "grey75")
  }
  p32 <- d[d$teilnehmerkennung == "TDU_032", ]
  p32 <- p32[order(p32$besuchsnummer), ]
  lines(match(p32$besuch, besuche), p32[[v]], col = "red", lwd = 3, type = "o", pch = 19)
  legend("topright", c("TDU_032", "andere Personen"), col = c("red", "grey75"),
         lwd = c(3, 1), bty = "n")
}
dev.off()

## 4e) Forest-Plot der drei Modelle (Fett und Muskel ohne TDU_032 B2)
forest_daten <- gesamt[gesamt$Daten == "ohne TDU_032 B2" |
                         gesamt$Zielgroesse %in% c("PDQ-39", "Gewicht"), ]
modellnamen <- c(Haupt = "Hauptmodell", Steigung = "zuf\u00e4llige Steigung",
                 Faktor = "Besuch als Faktor")
forest <- function(teil, titel, xlab) {
  y <- rev(seq_len(nrow(teil)))
  plot(teil$Unterschied, y, xlim = range(teil$KI_unten, teil$KI_oben, 0),
       ylim = c(0.5, nrow(teil) + 0.5), pch = 19, yaxt = "n",
       xlab = xlab, ylab = "", main = titel)
  segments(teil$KI_unten, y, teil$KI_oben, y, lwd = 2)
  abline(v = 0, lty = 2, col = "grey50")
  axis(2, at = y, las = 1, cex.axis = 0.8,
       labels = paste0(teil$Zielgroesse, ": ", modellnamen[teil$Modell]))
}
bild("forest.png", breite = 2600, hoehe = 1100)
layout(matrix(1:2, nrow = 1))
par(mar = c(5, 14, 4, 1))
forest(forest_daten[forest_daten$Zielgroesse == "PDQ-39", ], "PDQ-39",
       "Unterschied in Punkten (95-%-KI)")
forest(forest_daten[forest_daten$Zielgroesse != "PDQ-39", ],
       "Gewicht, Fett, Muskel (kg)",
       "Unterschied in kg (95-%-KI)")
mtext("Fett und Muskel ohne TDU_032 Besuch 2", side = 3, line = 0.2, cex = 0.8)
dev.off()

## 4f) UPDRS II nach Krankheitsdauer (Tertile wie in Skript 03)
grenzen <- quantile(basis$krankheitsdauer_jahre, c(0, 1/3, 2/3, 1), na.rm = TRUE)
basis$dauergruppe <- cut(basis$krankheitsdauer_jahre, breaks = grenzen,
                         include.lowest = TRUE, labels = c("kurz", "mittel", "lang"))
bild("anova_boxplot.png")
boxplot(mds_updrs_teil_2 ~ dauergruppe, data = basis, outline = FALSE,
        ylim = range(basis$mds_updrs_teil_2, na.rm = TRUE), col = "grey90",
        xlab = "Krankheitsdauer (Tertile)", ylab = "MDS-UPDRS II bei Besuch 1",
        main = "Motorische Alltagserfahrungen")
set.seed(1)
stripchart(mds_updrs_teil_2 ~ dauergruppe, data = basis, vertical = TRUE,
           method = "jitter", jitter = 0.12, pch = 19, add = TRUE)
dev.off()

## 4g) Spearman: UPDRS III gegen Gehgeschwindigkeit bei Besuch 1
sp <- cor.test(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt,
               method = "spearman", exact = FALSE)
bild("spearman.png")
plot(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt, pch = 19,
     col = farben[as.character(basis$gruppe)],
     xlab = "MDS-UPDRS III bei Besuch 1",
     ylab = "Bevorzugte Gehgeschwindigkeit (m/s)",
     main = "Symptomschwere und Gehgeschwindigkeit")
mtext(sprintf("Spearman rho = %.2f, p = %.3f", sp$estimate, sp$p.value),
      side = 3, line = 0.2, cex = 0.8)
legend("topright", names(farben), col = farben, pch = 19, bty = "n")
dev.off()

cat("\nGrafiken gespeichert:", paste(list.files("grafiken"), collapse = ", "), "\n")

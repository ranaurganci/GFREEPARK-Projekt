## =====================================================================
## GFREEPARK - Diagnostik-Abbildung und Kennzahlen fuer den Bericht
## Aus dem Projektordner starten (GFREEPARK-Projekt.Rproj oeffnen).
## Ausgabe: bericht/abbildungen/diagnostik.pdf
## =====================================================================
source("00_daten.R"); library(nlme)
dir.create("bericht/abbildungen", showWarnings = FALSE, recursive = TRUE)

## ANCOVA (wie 02)
anc <- merge(subset(d, besuchsnummer == 1, c(teilnehmerkennung, gruppe, mds_updrs_teil_3)),
             subset(d, besuchsnummer == 6, c(teilnehmerkennung, mds_updrs_teil_3)),
             by = "teilnehmerkennung", suffixes = c("_b1", "_b6"))
m_anc <- lm(mds_updrs_teil_3_b6 ~ mds_updrs_teil_3_b1 + gruppe, data = anc)

## ANOVA (wie 03)
b <- basis
b$dauer <- cut(b$krankheitsdauer_jahre, quantile(b$krankheitsdauer_jahre, 0:3/3),
               include.lowest = TRUE, labels = c("kurz", "mittel", "lang"))
m_aov <- aov(mds_updrs_teil_2 ~ dauer, data = b)
cat("ANOVA: Shapiro-Wilk p =", round(shapiro.test(resid(m_aov))$p.value, 3),
    "| Bartlett p =", round(bartlett.test(mds_updrs_teil_2 ~ dauer, data = b)$p.value, 3), "\n")

## Gemischtes Modell PDQ-39 (wie 04, Hauptmodell)
monate <- c("1" = 0, "2" = 1.5, "4" = 6, "5" = 9, "6" = 12)
d$monat <- unname(monate[as.character(d$besuchsnummer)])
m_pdq <- lme(pdq39_rohsumme ~ monat * gruppe, random = ~ 1 | teilnehmerkennung, data = d)

pdf("bericht/abbildungen/diagnostik.pdf", width = 10, height = 6.4)
par(mfrow = c(2, 3), mar = c(4.2, 4.2, 2.4, 1), las = 1)
qqnorm(resid(m_anc), main = "ANCOVA: QQ-Plot", pch = 19, cex = .7); qqline(resid(m_anc), col = "red")
qqnorm(resid(m_aov), main = "ANOVA: QQ-Plot", pch = 19, cex = .7); qqline(resid(m_aov), col = "red")
qqnorm(resid(m_pdq), main = "Gemischtes Modell PDQ-39: QQ-Plot", pch = 19, cex = .7); qqline(resid(m_pdq), col = "red")
plot(fitted(m_anc), resid(m_anc), pch = 19, cex = .7, xlab = "Angepasste Werte", ylab = "Residuen", main = "ANCOVA: Residuen"); abline(h = 0, col = "red")
plot(fitted(m_aov), resid(m_aov), pch = 19, cex = .7, xlab = "Angepasste Werte", ylab = "Residuen", main = "ANOVA: Residuen"); abline(h = 0, col = "red")
plot(fitted(m_pdq), resid(m_pdq), pch = 19, cex = .7, xlab = "Angepasste Werte", ylab = "Residuen", main = "PDQ-39: Residuen"); abline(h = 0, col = "red")
dev.off()

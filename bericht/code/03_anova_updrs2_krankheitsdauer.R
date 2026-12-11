## =====================================================================
## GFREEPARK - ANOVA: MDS-UPDRS Teil II nach Krankheitsdauer
## Unterscheiden sich die motorischen Alltagserfahrungen (MDS-UPDRS
## Teil II) zwischen Personen mit kurzer, mittlerer und langer
## Krankheitsdauer?
## =====================================================================

## 0) Daten vorbereiten --------------------------------------------------
source("00_daten.R")              # erzeugt basis (57 Personen, nur Besuch 1)

## 1) Gruppen nach Tertilen der Krankheitsdauer --------------------------
grenzen <- quantile(basis$krankheitsdauer_jahre, probs = c(0, 1/3, 2/3, 1),
                    na.rm = TRUE)
cat("Tertilgrenzen der Krankheitsdauer (Jahre):\n")
print(round(grenzen, 2))

## Intervalle: kurz <= 1. Grenze < mittel <= 2. Grenze < lang
basis$dauergruppe <- cut(basis$krankheitsdauer_jahre, breaks = grenzen,
                         include.lowest = TRUE,
                         labels = c("kurz", "mittel", "lang"))
table(basis$dauergruppe, useNA = "ifany")

## 2) Fehlende Werte und Beschreibung je Gruppe --------------------------
fehlend <- tapply(is.na(basis$mds_updrs_teil_2), basis$dauergruppe, sum)
cat("Fehlende Werte in MDS-UPDRS II je Gruppe:\n")
print(fehlend)
cat("Personen ohne Angabe zur Krankheitsdauer:",
    sum(is.na(basis$krankheitsdauer_jahre)), "\n")

beschreibung <- do.call(rbind, lapply(split(basis$mds_updrs_teil_2, basis$dauergruppe),
  function(x) data.frame(n = sum(!is.na(x)),
                         MW = mean(x, na.rm = TRUE),
                         SD = sd(x, na.rm = TRUE))))
round(beschreibung, 2)

## 3) Grafik: Boxplot mit Einzelwerten -----------------------------------
boxplot(mds_updrs_teil_2 ~ dauergruppe, data = basis, outline = FALSE,
        ylim = range(basis$mds_updrs_teil_2, na.rm = TRUE),
        col = c("#9fb8d0", "#e8c29a", "#d8a7b1"),
        xlab = "Krankheitsdauer", ylab = "MDS-UPDRS Teil II (Punkte)")
set.seed(1)                       # gleiche Streuung der Punkte bei jedem Lauf
stripchart(mds_updrs_teil_2 ~ dauergruppe, data = basis, vertical = TRUE,
           method = "jitter", jitter = 0.12, pch = 19, add = TRUE)

## 4) ANOVA ----------------------------------------------------------------
## H0: Die drei mittleren MDS-UPDRS-II-Werte sind gleich
modell_dauer <- aov(mds_updrs_teil_2 ~ dauergruppe, data = basis)
summary(modell_dauer)

## Paarvergleiche: Mittelwertdifferenzen mit 95-%-Konfidenzintervall
TukeyHSD(modell_dauer)

## Effektstaerke eta^2 = SS zwischen / SS gesamt
ss <- summary(modell_dauer)[[1]][["Sum Sq"]]
eta2 <- ss[1] / sum(ss)
cat("eta^2:", round(eta2, 3), "\n")

## 5) Voraussetzungen pruefen: Residuen ------------------------------------
pruefe_residuen(modell_dauer, "QQ-Plot der Residuen",
                "Residuen vs. angepasste Werte", "Angepasster Gruppenmittelwert")

## 6) Ergaenzend: Welch (ohne gleiche Varianzen) und Kruskal-Wallis --------
oneway.test(mds_updrs_teil_2 ~ dauergruppe, data = basis, var.equal = FALSE)
kruskal.test(mds_updrs_teil_2 ~ dauergruppe, data = basis)

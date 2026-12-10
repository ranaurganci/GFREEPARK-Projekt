## =====================================================================
## GFREEPARK - Grafiken fuer die Folien (Praesentation 17.12.2026)
## Erzeugt dieselben Abbildungen wie in den Folien, im Folien-Design
## (Hintergrund #F6F4EF, Kontrolle orange, Glutenfrei blau).
## Die Zahlen stammen aus denselben Modellen wie in 02 bis 05.
## Ausgabe: grafiken/folien/*.png
## =====================================================================
source("00_daten.R"); library(nlme)
set.seed(305)   # gleiche Zufallsstreuung (jitter) bei jedem Lauf
dir.create("grafiken/folien", showWarnings = FALSE, recursive = TRUE)
K <- "#C9762B"; G <- "#2B5C8A"; INK <- "#1F2A37"; GR <- "#8A94A0"; BG <- "#F6F4EF"
col_g <- c(Kontrolle=K, Glutenfrei=G)
monate <- c("1"=0,"2"=1.5,"4"=6,"5"=9,"6"=12); d$monat <- unname(monate[as.character(d$besuchsnummer)])
png_ <- function(f, w=1600, h=1100) { png(file.path("grafiken/folien", f), w, h, res=200, bg=BG, type="cairo"); par(family="sans", col.axis=INK, col.lab=INK, fg=GR, las=1, mar=c(4.5,4.8,1,1), bty="l", cex.axis=1.05, cex.lab=1.15) }
## ANCOVA
anc <- merge(subset(d, besuchsnummer==1, c(teilnehmerkennung, gruppe, mds_updrs_teil_3)),
             subset(d, besuchsnummer==6, c(teilnehmerkennung, mds_updrs_teil_3)), by="teilnehmerkennung", suffixes=c("_b1","_b6"))
m <- lm(mds_updrs_teil_3_b6 ~ mds_updrs_teil_3_b1 + gruppe, anc); print(coef(m))
png_("f_ancova.png")
plot(anc$mds_updrs_teil_3_b1, anc$mds_updrs_teil_3_b6, pch=19, col=adjustcolor(col_g[as.character(anc$gruppe)],.8), cex=1.3,
     xlab="UPDRS III bei Besuch 1 (Ausgangswert)", ylab="UPDRS III bei Besuch 6 (Endwert)")
cf <- coef(m); abline(cf[1], cf[2], col=K, lwd=3); abline(cf[1]+cf[3], cf[2], col=G, lwd=3, lty=2)
legend("topleft", c("Kontrolle (n = 27)","Glutenfrei (n = 30)"), col=c(K,G), pch=19, lwd=3, lty=c(1,2), bty="n", text.col=INK)
dev.off()
## Verlauf Mittelwert +- SE
verlauf <- function(v, ylab, f, rel=FALSE, data=d) {
  x <- data
  if (rel) { b <- setNames(x[x$besuchsnummer==1, v], x$teilnehmerkennung[x$besuchsnummer==1]); x$y <- x[[v]] - b[x$teilnehmerkennung] } else x$y <- x[[v]]
  mm <- with(x, tapply(y, list(monat, gruppe), mean, na.rm=TRUE)); se <- with(x, tapply(y, list(monat, gruppe), function(z) sd(z,na.rm=TRUE)/sqrt(sum(!is.na(z)))))
  t <- as.numeric(rownames(mm)); off <- c(-0.15, 0.15)
  png_(f)
  plot(NA, xlim=c(-0.5,12.5), ylim=range(c(mm-se, mm+se), na.rm=TRUE)+c(-.3,.3), xaxt="n", xlab="Besuch (Monate laut Dokumentation)", ylab=ylab)
  axis(1, at=t, labels=paste0("B", c(1,2,4,5,6), " \u00b7 ", c("0","1,5","6","9","12")))
  if (rel) abline(h=0, col=GR, lty=3)
  for (j in 1:2) { tt <- t+off[j]; arrows(tt, mm[,j]-se[,j], tt, mm[,j]+se[,j], angle=90, code=3, length=.04, col=col_g[j], lwd=2)
    lines(tt, mm[,j], col=col_g[j], lwd=3, lty=j); points(tt, mm[,j], pch=19, col=col_g[j], cex=1.4) }
  legend("bottomleft", c("Kontrolle","Glutenfrei"), col=c(K,G), lwd=3, lty=1:2, pch=19, bty="n", text.col=INK)
  dev.off(); print(round(mm,2))
}
verlauf("pdq39_rohsumme", "PDQ-39 Rohsumme (Mittelwert \u00b1 SE)", "f_pdq.png")
verlauf("gewicht_kg", "Gewicht: \u00c4nderung zu Besuch 1 (kg)", "f_gewicht.png", rel=TRUE)
d2 <- subset(d, !(teilnehmerkennung=="TDU_032" & besuchsnummer==2))
verlauf("fettmasse", "Fettmasse: \u00c4nderung zu Besuch 1 (kg)", "f_fett.png", rel=TRUE, data=d2)
verlauf("muskelmasse", "Muskelmasse: \u00c4nderung zu Besuch 1 (kg)", "f_muskel.png", rel=TRUE, data=d2)
## TDU_032
p <- d[d$teilnehmerkennung=="TDU_032",]; o <- d[d$teilnehmerkennung!="TDU_032",]
png_("f_tdu032.png", 1600, 1000); par(mfrow=c(1,2), mar=c(4.5,4.8,2.2,1))
for (v in c("fettmasse","muskelmasse")) {
  plot(jitter(o$monat,.6), o[[v]], pch=19, col=adjustcolor(GR,.35), xaxt="n", xlab="Monat", ylab=paste(ifelse(v=="fettmasse","Fettmasse","Muskelmasse"),"(kg)"))
  axis(1, at=c(0,1.5,6,9,12), labels=c("0","1,5","6","9","12")); lines(p$monat, p[[v]], col="#B23A48", lwd=3); points(p$monat, p[[v]], pch=19, col="#B23A48", cex=1.6)
  mtext(ifelse(v=="fettmasse","Fettmasse","Muskelmasse"), 3, .5, adj=0, col=INK, font=2, cex=1.2) }
dev.off()
## ANOVA
b <- basis; b$tertil <- cut(b$krankheitsdauer_jahre, quantile(b$krankheitsdauer_jahre, 0:3/3), include.lowest=TRUE, labels=c("kurz","mittel","lang"))
print(table(b$tertil)); print(tapply(b$mds_updrs_teil_2, b$tertil, mean))
png_("f_anova.png")
boxplot(mds_updrs_teil_2 ~ tertil, b, col=adjustcolor(c("#C8D6E3","#8FAECB","#2B5C8A"),.9), border=INK, outline=FALSE, xlab="Krankheitsdauer (Drittel)", ylab="UPDRS II bei Besuch 1", names=c("kurz\n< 4,7 J.","mittel\n4,7\u20137,9 J.","lang\n> 7,9 J."), mgp=c(3.2,1.8,0))
stripchart(mds_updrs_teil_2 ~ tertil, b, vertical=TRUE, method="jitter", pch=19, col=adjustcolor(INK,.55), add=TRUE)
points(1:3, tapply(b$mds_updrs_teil_2, b$tertil, mean), pch=23, bg="#F2C14E", cex=2)
dev.off()
## Spearman
png_("f_spearman.png")
plot(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt, pch=19, col=adjustcolor(col_g[as.character(basis$gruppe)],.8), cex=1.3, xlab="UPDRS III bei Besuch 1", ylab="Gehgeschwindigkeit, bevorzugt (m/s)")
lines(lowess(basis$mds_updrs_teil_3, basis$gehgeschwindigkeit_bevorzugt), col=INK, lwd=3)
legend("topright", c("Kontrolle","Glutenfrei","gegl\u00e4tteter Trend"), col=c(K,G,INK), pch=c(19,19,NA), lwd=c(NA,NA,3), bty="n", text.col=INK)
dev.off()
## Forest: drei Modelle
eff <- function(v, data) {
  r1 <- lme(reformulate("monat*gruppe",response=v), random=~1|teilnehmerkennung, data=data, na.action=na.omit)
  r2 <- lme(reformulate("monat*gruppe",response=v), random=~monat|teilnehmerkennung, data=data, na.action=na.omit, control=lmeControl(opt="optim"))
  r3 <- lme(reformulate("besuch*gruppe",response=v), random=~1|teilnehmerkennung, data=data, na.action=na.omit)
  g <- function(mod, term, k) { ci <- intervals(mod, which="fixed")$fixed[term,]*k; c(ci, p=summary(mod)$tTable[term,"p-value"]) }
  rbind(Hauptmodell=g(r1,"monat:gruppeGlutenfrei",12), Steigung=g(r2,"monat:gruppeGlutenfrei",12), Faktor=g(r3,"besuch6:gruppeGlutenfrei",1))
}
res <- list(PDQ=eff("pdq39_rohsumme",d), Gewicht=eff("gewicht_kg",d), Fett=eff("fettmasse",d), Fett_ohne=eff("fettmasse",d2), Muskel=eff("muskelmasse",d), Muskel_ohne=eff("muskelmasse",d2))
for (n in names(res)) { cat(n,"\n"); print(round(res[[n]],3)) }


## Forest-Plot der drei Modelle
INK <- "#1F2A37"; GR <- "#8A94A0"; BG <- "#F6F4EF"; G <- "#2B5C8A"
png("grafiken/folien/f_forest.png", 2000, 1100, res=200, bg=BG, type="cairo")
layout(matrix(1:2,1), widths=c(1,1.5)); par(family="sans", col.axis=INK, fg=GR, las=1, bty="n")
mods <- c("Hauptmodell","Zuf\u00e4llige Steigung","Besuch als Faktor")
fp <- function(lst, labs, xlab, xl) {
  n <- length(lst); y <- c(); rows <- list()
  for (i in seq_along(lst)) for (j in 1:3) { y <- c(y, (n-i)*4 + (3-j) + 1); rows[[length(rows)+1]] <- lst[[i]][j,] }
  par(mar=c(4.5, 1, 1, 1))
  plot(NA, xlim=xl, ylim=c(0.4, n*4), yaxt="n", xlab=xlab, ylab="", cex.lab=1.1)
  abline(v=0, col=INK, lty=2)
  for (k in seq_along(rows)) { r <- rows[[k]]; sig <- r["upper"] < 0 | r["lower"] > 0
    segments(r["lower"], y[k], r["upper"], y[k], lwd=4, col=ifelse(sig, G, GR)); points(r["est."], y[k], pch=c(19,15,17)[(k-1)%%3+1], col=ifelse(sig,G,GR), cex=1.6) }
  for (i in seq_along(lst)) text(xl[1], (n-i)*4+3.75, labs[i], adj=0, font=2, col=INK, cex=1.1)
}
fp(list(res$PDQ), "PDQ-39 (Punkte)", "Unterschied GF \u2212 K nach 12 Monaten", c(-13,2))
fp(list(res$Gewicht, res$Fett_ohne, res$Muskel_ohne), c("Gewicht","Fettmasse*","Muskelmasse*"), "Unterschied GF \u2212 K nach 12 Monaten (kg)", c(-4.5,2.2))
dev.off()

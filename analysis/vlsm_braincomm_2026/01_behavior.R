# Build the per-patient behaviour table for the Brain Communications VLSM.
# II and paretic MVC = mean of baseline sessions (phase 0, 1) of pre_kinematics_2.4.26.csv
# (the Experiment 3 data). nMVF = paretic MVC / |non-paretic MVC| (MVCData.csv, Session 4,
# Paretic 2, index finger). Run from anywhere: Rscript 01_behavior.R <claude_analysis/data> <out.csv>
a <- commandArgs(TRUE)
src <- a[1]; out <- a[2]
k <- read.csv(file.path(src, "pre_kinematics_2.4.26.csv"), fileEncoding = "UTF-8-BOM")
k <- k[k$group == "stroke" & k$phase %in% c(0, 1), ]
cols <- c("II.FLEX.I", "II.EXT.I", "MVC.FLEX.I", "MVC.EXT.I")
b <- aggregate(k[cols], k[c("pcode", "side")], mean)
m <- read.csv(file.path(src, "MVCData.csv"))
np <- m[m$Finger == 2 & m$Session == 4 & m$Paretic == 2, ]
npF <- setNames(abs(np$MVC[np$Direction == 1]), np$pcode[np$Direction == 1])
npE <- setNames(abs(np$MVC[np$Direction == 2]), np$pcode[np$Direction == 2])
b$nMVF.FLEX.I <- b$MVC.FLEX.I / npF[as.character(b$pcode)]
b$nMVF.EXT.I  <- b$MVC.EXT.I  / npE[as.character(b$pcode)]
b <- b[order(b$pcode), ]
write.csv(b, out, row.names = FALSE)
print(summary(b[-(1:2)])); cat("n =", nrow(b), "| side:", table(b$side), "\n")

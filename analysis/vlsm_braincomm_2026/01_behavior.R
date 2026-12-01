# Build the per-patient behaviour table for the Brain Communications VLSM.
# II and paretic MVC = mean of baseline sessions (phase 0, 1) of pre_kinematics_2.4.26.csv
# (the Experiment 3 data). nMVF = paretic MVC / |non-paretic MVC| (MVCData.csv, Session 4,
# Paretic 2, index finger). Run from anywhere: Rscript 01_behavior.R <claude_analysis/data> <out.csv> [finger]
# Optional finger = column suffix I (index, default), M (middle), R (ring), L (little); MVCData Finger code 2/3/4/5;
# or A = average over the 5 fingers (see below).
a <- commandArgs(TRUE)
src <- a[1]; out <- a[2]; fg <- if (length(a) >= 3) a[3] else 'I'
# fg = A (finger average): per-finger II and per-finger nMVF ratio (paretic / non-paretic, Finger 1-5) are computed
# for all 5 fingers (T, I, M, R, L) and averaged per patient (mean of available fingers; ratios averaged, not ratio of means).
if (fg == 'A') {
  k <- read.csv(file.path(src, "pre_kinematics_2.4.26.csv"), fileEncoding = "UTF-8-BOM")
  k <- k[k$group == "stroke" & k$phase %in% c(0, 1), ]
  m <- read.csv(file.path(src, "MVCData.csv"))
  F5 <- c(T = 1, I = 2, M = 3, R = 4, L = 5); b <- NULL
  for (f in names(F5)) {
    cols <- paste0(c("II.FLEX.", "II.EXT.", "MVC.FLEX.", "MVC.EXT."), f)
    bf <- aggregate(k[cols], k[c("pcode", "side")], mean, na.action = na.pass)
    np <- m[m$Finger == F5[[f]] & m$Session == 4 & m$Paretic == 2, ]
    npF <- setNames(abs(np$MVC[np$Direction == 1]), np$pcode[np$Direction == 1])
    npE <- setNames(abs(np$MVC[np$Direction == 2]), np$pcode[np$Direction == 2])
    bf[[paste0("npMVC.FLEX.", f)]] <- unname(npF[as.character(bf$pcode)])
    bf[[paste0("nMVF.FLEX.", f)]] <- bf[[cols[3]]] / npF[as.character(bf$pcode)]
    bf[[paste0("nMVF.EXT.", f)]]  <- bf[[cols[4]]] / npE[as.character(bf$pcode)]
    b <- if (is.null(b)) bf else merge(b, bf, by = c("pcode", "side"), all = TRUE)
  }
  av <- function(x) { v <- b[paste0(x, ".", names(F5))]; r <- rowMeans(v, na.rm = TRUE); r[is.nan(r)] <- NA
    nf <- rowSums(!is.na(v)); cat(sprintf("%-10s patients with 1-4 of 5 fingers: %d; with 0: %d
", x, sum(nf > 0 & nf < 5), sum(nf == 0))); r }
  for (x in c("II.FLEX", "II.EXT", "MVC.FLEX", "MVC.EXT", "nMVF.FLEX", "nMVF.EXT")) b[[paste0(x, ".A")]] <- av(x)
  cat("non-paretic flexion MVC >= 19.95 N (20 N ceiling), per finger (n non-missing):
")
  for (f in names(F5)) { v <- b[[paste0("npMVC.FLEX.", f)]]; cat(sprintf("  %s: %d / %d
", f, sum(v >= 19.95, na.rm = TRUE), sum(!is.na(v)))) }
  b <- b[order(b$pcode), ]
  write.csv(b, out, row.names = FALSE)
  print(summary(b[paste0(c("II.FLEX", "II.EXT", "nMVF.FLEX", "nMVF.EXT"), ".A")])); cat("n =", nrow(b), "| side:", table(b$side), "
")
  quit(save = "no")
}
fcode <- c(I = 2, M = 3, R = 4, L = 5)[[fg]]
k <- read.csv(file.path(src, "pre_kinematics_2.4.26.csv"), fileEncoding = "UTF-8-BOM")
k <- k[k$group == "stroke" & k$phase %in% c(0, 1), ]
cols <- paste0(c("II.FLEX.", "II.EXT.", "MVC.FLEX.", "MVC.EXT."), fg)
b <- aggregate(k[cols], k[c("pcode", "side")], mean)
m <- read.csv(file.path(src, "MVCData.csv"))
np <- m[m$Finger == fcode & m$Session == 4 & m$Paretic == 2, ]
npF <- setNames(abs(np$MVC[np$Direction == 1]), np$pcode[np$Direction == 1])
npE <- setNames(abs(np$MVC[np$Direction == 2]), np$pcode[np$Direction == 2])
b[[paste0("nMVF.FLEX.", fg)]] <- b[[cols[3]]] / npF[as.character(b$pcode)]
b[[paste0("nMVF.EXT.", fg)]]  <- b[[cols[4]]] / npE[as.character(b$pcode)]
b <- b[order(b$pcode), ]
write.csv(b, out, row.names = FALSE)
print(summary(b[-(1:2)])); cat("n =", nrow(b), "| side:", table(b$side), "\n")

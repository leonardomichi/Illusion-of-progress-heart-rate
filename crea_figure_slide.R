###################################
# Figures and numbers for the slides
# Run after Illusione_progresso.R (it uses risultati_illusione.RData)
# Creates the folder fig/ with 3 figures (ggplot2) and numeri.tex for LaTeX
# (the diagram of the four validations is drawn in the slides, with TikZ)
###################################
library(ggplot2)
library(grid)
load("risultati_illusione.RData")
dir.create("fig", showWarnings = FALSE)

acc <- "#9C1A47"; rfc <- "#008C82"; vio <- "#6A4CE2"; gri <- "#A3A3A3"; blu <- "#4A7C9C"; ard <- "#3D4F5C"
testo <- "#333333"; testo2 <- "#666666"
# colours of the models: checked for colour blindness (grey = the baseline, named on the plot)
col.mod <- c(line = gri, linear = rfc, KNN = vio, forest = acc)
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
f1 <- function(x) formatC(x, format = "f", digits = 1)
f2 <- function(x) formatC(x, format = "f", digits = 2)
segno <- function(x, f = f1) ifelse(x > 0, paste0("+", f(x)), paste0("$-$", f(abs(x))))

# one style for all the figures: light horizontal grid, grey axis text, no legend box
tema <- theme_minimal(base_size = 9, base_family = "Helvetica") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = 0.3),
        axis.text = element_text(colour = testo2), axis.title = element_text(colour = testo),
        plot.title = element_text(size = 8.5, face = "bold", colour = testo, hjust = 0),
        legend.position = "none", plot.margin = margin(4, 6, 2, 2))

######## 1. One run in windows of 20 s: heart rate follows speed, and late
id1 <- unique(H1$id)
durata <- tapply(H1$minuti, H1$id, max)[id1]
sd.vel <- tapply(H1$vel, H1$id, sd)[id1]
cand <- id1[durata >= 35 & durata <= 60]
es <- cand[which.max(sd.vel[cand])]           # the run with the most changes of speed
x <- subset(H1, id == es)
x <- x[order(x$k), ]
x$tratto <- cumsum(c(TRUE, diff(x$k) > 1))     # stretches without missing windows (stops)
lungo <- rbind(data.frame(minuti = x$minuti, valore = x$vel, tratto = x$tratto, var = "speed (m/s)"),
               data.frame(minuti = x$minuti, valore = x$fc, tratto = x$tratto, var = "heart rate (bpm)"))
lungo$var <- factor(lungo$var, levels = c("speed (m/s)", "heart rate (bpm)"))
g1 <- ggplot(lungo, aes(minuti, valore, colour = var, group = interaction(var, tratto))) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 0.45) +
  facet_wrap(~ var, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c(blu, acc)) +
  labs(x = "minutes from the start (one point = one window of 20 s)", y = NULL) +
  tema + theme(panel.spacing = unit(3, "pt"),
               strip.text = element_text(hjust = 0, colour = testo, size = 8, margin = margin(1, 0, 1, 0)))
ggsave("fig/corsa_esempio.pdf", g1, width = 4.6, height = 1.55)

######## 2. RMSE of the 4 models with the 4 schemes
d2 <- data.frame(schema = rep(1:4, 4), rmse = as.vector(tab),
                 modello = factor(rep(colnames(tab), each = 4), levels = names(col.mod)))
nomi <- c(line = "line (speed only)", linear = "linear model", KNN = "KNN", forest = "random forest")
g2 <- ggplot(d2, aes(schema, rmse, colour = modello)) +
  annotate("segment", x = 2.75, xend = 4.3, y = rmse.H2, yend = rmse.H2, linetype = "dashed",
           colour = testo2, linewidth = 0.45) +
  annotate("text", x = 4.3, y = rmse.H2 - 0.8, hjust = 1, size = 2.6, colour = testo2,
           label = paste0("new run inside Jul-Dec (linear): ", f1(rmse.H2))) +
  geom_line(linewidth = 0.8) +
  geom_point(aes(fill = modello), shape = 21, colour = "white", stroke = 0.6, size = 2.2) +
  geom_text(data = subset(d2, schema == 1), aes(x = 0.86, label = nomi[as.character(modello)]),
            hjust = 1, colour = testo, size = 2.9) +
  annotate("text", x = 1, y = oob - 0.85, hjust = 0.5, size = 2.6, colour = testo2,
           label = paste0("forest OOB: ", f1(oob))) +
  scale_colour_manual(values = col.mod) +
  scale_fill_manual(values = col.mod) +
  scale_x_continuous(breaks = 1:4, limits = c(-0.3, 4.35),
                     labels = c("A  random CV\n(Jan-Jun)", "B  new run\n(Jan-Jun)",
                                "C  future\n(Jul-Dec)", "D  updated\n(Jul-Dec)")) +
  scale_y_continuous(breaks = seq(2, 12, 2), limits = c(1.6, 12)) +
  labs(x = NULL, y = "RMSE (bpm)") +
  tema + theme(axis.text.x = element_text(colour = testo, lineheight = 0.95))
ggsave("fig/rmse_schemi.pdf", g2, width = 4.6, height = 1.8)

######## 3. My heart changes: the cause and what it does to the June model
# left: median heart rate at an easy pace (3.0-3.3 m/s), month by month
dm <- data.frame(mese = 1:12, fc = as.numeric(fc.mese))
g3a <- ggplot(dm, aes(mese, fc)) +
  annotate("rect", xmin = 0.5, xmax = 6.5, ymin = -Inf, ymax = Inf, fill = "#F0F0F0") +
  annotate("text", x = 3.5, y = 173.6, label = "training of C", size = 2.6, colour = testo2) +
  geom_line(colour = ard, linewidth = 0.8) +
  geom_point(shape = 21, fill = ard, colour = "white", stroke = 0.6, size = 2) +
  scale_x_continuous(breaks = 1:12, labels = substr(month.abb, 1, 1), expand = expansion(add = 0.3)) +
  scale_y_continuous(limits = c(154, 174.5)) +
  labs(x = NULL, y = "bpm at 3.0-3.3 m/s", title = "Same pace, lower heart rate") +
  tema + theme(plot.margin = margin(4, 12, 2, 2))
# right: mean error of each run in July-December, linear model, smoothed with lowess
gg <- as.numeric(per.corsa$data)
pc <- rbind(data.frame(data = per.corsa$data, err = per.corsa$C, chi = "C"),
            data.frame(data = per.corsa$data, err = per.corsa$D, chi = "D"))
liscio <- rbind(data.frame(lowess(gg, per.corsa$C, f = 0.5), chi = "C"),
                data.frame(lowess(gg, per.corsa$D, f = 0.5), chi = "D"))
liscio$data <- as.Date(liscio$x, origin = "1970-01-01")
fine <- do.call(rbind, lapply(split(liscio, liscio$chi), function(z) z[which.max(z$x), ]))
fine$nome <- c(C = "June model (C)", D = "updated (D)")[fine$chi]
mesi <- seq(as.Date("2026-07-01"), as.Date("2026-12-01"), by = "month")
g3b <- ggplot() +
  geom_hline(yintercept = 0, colour = "#BDBDBD", linewidth = 0.35) +
  geom_point(data = pc, aes(data, err, colour = chi), size = 0.8, alpha = 0.45) +
  geom_line(data = liscio, aes(data, y, colour = chi), linewidth = 0.9) +
  geom_text(data = fine, aes(data + 4, y, label = nome), hjust = 0, size = 2.7, colour = testo) +
  scale_colour_manual(values = c(C = acc, D = rfc)) +
  scale_x_date(breaks = mesi, labels = c("Jul", "Aug", "Sep", "Oct", "Nov", "Dec"),
               expand = expansion(mult = c(0.03, 0.62))) +
  labs(x = NULL, y = "observed - predicted (bpm)", title = "Mean error of each run") +
  tema
pdf("fig/deriva.pdf", width = 4.6, height = 1.65)
grid.newpage()
pushViewport(viewport(layout = grid.layout(1, 2, widths = unit(c(0.45, 0.55), "npc"))))
print(g3a, vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
print(g3b, vp = viewport(layout.pos.row = 1, layout.pos.col = 2))
dev.off()

######## Numbers for the slides (numeri.tex)
mm <- function(nome, valore) sprintf("\\newcommand{\\%s}{%s}", nome, valore)
lettere <- c("A", "B", "C", "D")
nomi.mod <- c(line = "line", linear = "lin", KNN = "knn", forest = "for")
righe.tab <- unlist(lapply(1:4, function(i) sapply(1:4, function(j)
  mm(paste0("v", lettere[i], nomi.mod[j]), f1(tab[i, j])))))
bias.mese <- tapply(err.C[, "linear"], H2$mese, mean)
aumento <- 100 * (tab["C", ] / tab["B", ] - 1)
num <- c(
  mm("vNcorse", length(unique(d$id))), mm("vNfin", f0(nrow(d))),
  mm("vNcorseUno", length(unique(H1$id))), mm("vNcorseDue", length(unique(H2$id))),
  mm("vNfinUno", f0(nrow(H1))), mm("vNfinDue", f0(nrow(H2))), mm("vSdFC", f1(sd(H1$fc))),
  righe.tab, mm("vOOB", f1(oob)), mm("vkA", k.A), mm("vkB", k.B),
  mm("vGainA", round(100 * (1 - tab["A", "forest"] / tab["A", "linear"]))),
  sapply(1:4, function(j) mm(paste0("vAum", nomi.mod[j]), round(aumento[j]))),
  mm("vSdRun", f1(sd.run)), mm("vSdE", f1(sd.e)), mm("vSdTot", f1(sqrt(sd.run^2 + sd.e^2))),
  mm("vICC", f2(icc)), mm("vAC", f2(ac1)),
  mm("vStessa", round(100 * quota.stessa)), mm("vStessaNT", round(100 * quota.stessa.nt)),
  mm("vCaso", f1(100 / length(unique(H1$id)))),
  mm("vQuotaDrift", round(100 * quota.drift)), mm("vDriftRMS", f1(sqrt(mean(ave(err.C[, "linear"], H2$mese)^2)))), mm("vRmseHdue", f1(rmse.H2)),
  mm("vBiasMin", segno(min(bias.mese))), mm("vMeseBiasMin", month.name[as.numeric(names(which.min(bias.mese)))]),
  mm("vFCgen", f0(fc.mese["1"])), mm("vFCgiu", f0(fc.mese["6"])), mm("vFCdic", f0(fc.mese["12"])),
  mm("vTempUno", segno(b.temp["H1"], f2)), mm("vTempDue", segno(b.temp["H2"], f2)),
  mm("vTempMese", segno(b.temp["within.month"], f2)),
  mm("vNtOOB", f1(senza.temp["oob"])), mm("vNtFut", f1(senza.temp["future"])),
  mm("vTOOB", f1(con.tempo["oob.forest"])), mm("vTFut", f1(con.tempo["future.forest"])),
  mm("vTSlope", segno(con.tempo["slope.30.days"])), mm("vTFutLin", f1(con.tempo["future.linear"])),
  mm("vFinestra", finestra), mm("vNtree", n.tree))
writeLines(num, "numeri.tex")
cat(num, sep = "\n")

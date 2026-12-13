###################################
# The illusion of progress in my heart rate
# Four models and four ways to validate them, on my 2026 runs
# MASL contest, 16 December 2026 - Leonardo Michi
###################################
# Hand, D. J. (2006). Classifier technology and the illusion of progress.
# Statistical Science 21(1), 1-14.
#
# Part 1: data. All my 2026 outdoor runs recorded with the chest strap, in windows of 20 s
# Part 2: four models, from a line to a random forest
# Part 3: four ways to validate them
#   A. random 10-fold CV on the windows of January-June (as in most tutorials)
#   B. leave one run out, January-June
#   C. the future: train on January-June, test on July-December
#   D. monthly update: every month of July-December, train on the 3 months before
# Part 4: why? The leak of random CV and the drift of my heart
#
# Packages: randomForest, FNN, lme4
# Data in the working directory, made from my Strava export with estrai_corse_fit.py:
#   corse_2026_elenco.csv   one row per 2026 run: date, km, weather temperature temp (C),
#                           with the reason if excluded
#   corse_2026_secondi.csv  one row per second: run id, time t (s), heart rate fc (bpm),
#                           speed vel (m/s), altitude alt (m), distance dist (m)
# Running time: about 7 minutes (mostly the random forests of parts 3B and 4e)

library(randomForest)
library(FNN)
library(lme4)


###################################
# Part 1: data
###################################
elenco <- read.csv("corse_2026_elenco.csv", colClasses = c(id = "character"))
table(elenco$escluso)          # why some 2026 runs are left out ("" = kept)
secondi <- read.csv("corse_2026_secondi.csv", colClasses = c(id = "character"))
secondi <- subset(secondi, fc >= 80)   # a few seconds with the strap losing contact

######## (a) One sample every 20 s
secondi$k <- secondi$t %/% 20 + 1
d <- aggregate(cbind(fc, vel) ~ id + k, data = secondi, FUN = mean)
n <- aggregate(fc ~ id + k, data = secondi, FUN = length)
fine <- aggregate(cbind(alt, dist) ~ id + k, data = secondi,
                  FUN = function(x) x[length(x)])       # at the end of the window
chiave <- paste(d$id, d$k)
d$nsec <- n$fc[match(chiave, paste(n$id, n$k))]
d$alt <- fine$alt[match(chiave, paste(fine$id, fine$k))]
d$dist <- fine$dist[match(chiave, paste(fine$id, fine$k))]

######## (b) The predictors
# value of a variable j windows before, in the same run (NA if that window is missing)
prima <- function(x, j) x[match(paste(d$id, d$k - j), chiave)]
# speed in the 2 minutes before: heart rate lags behind speed
d$vel.prima <- rowMeans(sapply(1:6, function(j) prima(d$vel, j)), na.rm = TRUE)
# grade (%) in the last minute, from the barometric altitude and the distance
dd <- d$dist - prima(d$dist, 3)
d$pendenza <- 100 * (d$alt - prima(d$alt, 3)) / dd
d$pendenza[is.na(dd) | dd < 20] <- NA           # less than 20 m in a minute: no grade
d$pendenza <- pmax(pmin(d$pendenza, 15), -15)    # cut a few jumps of the altimeter
d$minuti <- d$k * 20 / 60                        # minutes from the start: cardiac drift
d$temp <- elenco$temp[match(d$id, elenco$id)]    # weather temperature of the run (C)
d$data <- as.Date(elenco$data[match(d$id, elenco$id)])
d$mese <- as.numeric(format(d$data, "%m"))

# no first 3 minutes (warm-up, and the 2 minutes before are needed), no stops
d <- subset(d, nsec >= 10 & k >= 9 & vel >= 1.5 & !is.na(vel.prima) & !is.na(pendenza))
d <- d[order(d$data, d$id, d$k), ]
length(unique(d$id)); nrow(d)                    # runs and windows
summary(d[, c("fc", "vel", "vel.prima", "pendenza", "minuti", "temp")])

# The two halves of the year
H1 <- subset(d, mese <= 6)      # January-June: what I know at the end of June
H2 <- subset(d, mese >= 7)      # July-December: the future
c(runs.H1 = length(unique(H1$id)), windows.H1 = nrow(H1),
  runs.H2 = length(unique(H2$id)), windows.H2 = nrow(H2))
sd(H1$fc)                       # the error of predicting the mean: the one to beat

######## (c) Same pace, different heart rate
# median heart rate at an easy pace (3.0-3.3 m/s), month by month
lento <- subset(d, vel >= 3.0 & vel <= 3.3)
fc.mese <- tapply(lento$fc, lento$mese, median)
round(fc.mese, 1)                               # my heart gets fitter during the year


###################################
# Part 2: four models, from a line to a forest
###################################
# 1. line:    heart rate ~ speed (lm)
# 2. linear:  lm with the 5 predictors
# 3. KNN:     k nearest neighbours on the 5 standardized predictors (FNN, as in Lab_Reg)
# 4. forest:  random forest (as in Lab_RF)
form <- fc ~ vel + vel.prima + pendenza + minuti + temp
xv <- c("vel", "vel.prima", "pendenza", "minuti", "temp")
modelli <- c("line", "linear", "KNN", "forest")
n.tree <- 100   #### Modify to check the effect (the OOB error is flat after about 50 trees)
mtry <- 2       # 2 of the 5 predictors at each split

# KNN with the predictors standardized on the training data
my.knn <- function(train, test, k){
  m <- colMeans(train[, xv]); s <- apply(train[, xv], 2, sd)
  knn.reg(train = scale(train[, xv], m, s), test = scale(test[, xv], m, s),
          y = train$fc, k = k)$pred
}

# fit the 4 models on train and predict test
my.predict <- function(train, test, k){
  pred <- matrix(NA, nrow(test), 4, dimnames = list(NULL, modelli))
  pred[, "line"] <- predict(lm(fc ~ vel, data = train), test)
  pred[, "linear"] <- predict(lm(form, data = train), test)
  pred[, "KNN"] <- my.knn(train, test, k)
  pred[, "forest"] <- predict(randomForest(form, data = train, ntree = n.tree, mtry = mtry), test)
  return(pred)
}
rmse <- function(e) sqrt(mean(e^2))


###################################
# Part 3: four ways to validate
###################################
set.seed(111) # always set the seed for reproducibility
fold.A <- sample(rep(1:10, length = nrow(H1)))  # A: each window to a random fold
fold.B <- match(H1$id, unique(H1$id))           # B: each run is a fold
max(fold.B)                                     # leave one run out: 52 folds

######## Choosing k of KNN by CV (as in Lab_Reg), with the folds of A and of B
k.values <- c(1, 3, 5, 10, 25, 50, 100, 200, 400)
err.knn <- matrix(NA, 2, length(k.values), dimnames = list(c("A", "B"), k.values))
for (j in 1:length(k.values)){
  pa <- pb <- rep(NA, nrow(H1))
  for (f in 1:max(fold.A)) pa[fold.A == f] <- my.knn(H1[fold.A != f, ], H1[fold.A == f, ], k.values[j])
  for (f in 1:max(fold.B)) pb[fold.B == f] <- my.knn(H1[fold.B != f, ], H1[fold.B == f, ], k.values[j])
  err.knn[, j] <- c(rmse(H1$fc - pa), rmse(H1$fc - pb))
}
round(err.knn, 2)
k.A <- k.values[which.min(err.knn["A", ])]   # random CV wants few neighbours
k.B <- k.values[which.min(err.knn["B", ])]   # leave one run out wants many more
c(k.A, k.B)
# the same with caret, as in Lab_Reg:
# train(form, data = H1, method = "knn", preProcess = c("center", "scale"),
#       tuneGrid = data.frame(k = k.values),
#       trControl = trainControl(method = "cv", index = groupKFold(H1$id, k = 52)))

######## A. Random 10-fold CV on the windows
pred.A <- matrix(NA, nrow(H1), 4, dimnames = list(NULL, modelli))
for (f in 1:10){
  set.seed(111 + f) ### inside the cycle, depending on f
  pred.A[fold.A == f, ] <- my.predict(H1[fold.A != f, ], H1[fold.A == f, ], k.A)
}

######## B. Leave one run out
pred.B <- matrix(NA, nrow(H1), 4, dimnames = list(NULL, modelli))
for (f in 1:max(fold.B)){
  set.seed(111 + f)
  pred.B[fold.B == f, ] <- my.predict(H1[fold.B != f, ], H1[fold.B == f, ], k.B)
}

######## C. The future: train on January-June, test on July-December
set.seed(111)
pred.C <- my.predict(H1, H2, k.B)

######## D. Monthly update: train on the months before, test the month
finestra <- 3   #### Modify to check the effect (months; 12 = all the months before)
pred.D <- matrix(NA, nrow(H2), 4, dimnames = list(NULL, modelli))
for (m in 7:12){
  set.seed(111 + m)
  train <- subset(d, mese >= m - finestra & mese < m)
  pred.D[H2$mese == m, ] <- my.predict(train, H2[H2$mese == m, ], k.B)
}

######## The out-of-bag error of the forest (Lab_RF)
set.seed(111)
rf.H1 <- randomForest(form, data = H1, ntree = n.tree, mtry = mtry)
oob <- sqrt(rf.H1$mse[n.tree])
plot(sqrt(rf.H1$mse), type = "l", col = "#A20045", xlab = "trees", ylab = "OOB RMSE")

######## Results: RMSE (bpm)
tab <- rbind(A = apply(H1$fc - pred.A, 2, rmse),
             B = apply(H1$fc - pred.B, 2, rmse),
             C = apply(H2$fc - pred.C, 2, rmse),
             D = apply(H2$fc - pred.D, 2, rmse))
round(tab, 2)
round(oob, 2)                                   # OOB: as optimistic as random CV
round(100 * (1 - tab[, "forest"] / tab[, "linear"]))   # gain of the forest on the linear model (%)
round(100 * (1 - tab[, "linear"] / tab[, "line"]))     # gain of the 4 predictors added to speed (%)


###################################
# Part 4: why?
###################################
######## (a) The leak: the windows of a run are not independent
# mixed model: a level for each run (the form of the day) plus noise
mm <- lmer(update(form, . ~ . + (1 | id)), data = H1)
vc <- as.data.frame(VarCorr(mm))
sd.run <- vc$sdcor[1]; sd.e <- vc$sdcor[2]
icc <- vc$vcov[1] / sum(vc$vcov)
round(c(sd.run = sd.run, sd.e = sd.e, sd.tot = sqrt(sum(vc$vcov)), icc = icc), 2)
# a new run brings a new level: the error of B cannot go much below sd.tot
# noise of two consecutive windows of the same run
r <- residuals(mm)
dopo <- which(H1$id[-1] == H1$id[-nrow(H1)] & diff(H1$k) == 1)
ac1 <- cor(r[dopo], r[dopo + 1])
round(ac1, 2)
# the 10 nearest neighbours of each window (standardized predictors): which run are they from?
X <- scale(H1[, xv])
vicini <- get.knn(X, k = 10)$nn.index
quota.stessa <- mean(matrix(H1$id[vicini], ncol = 10) == H1$id)
vicini.nt <- get.knn(X[, xv != "temp"], k = 10)$nn.index
quota.stessa.nt <- mean(matrix(H1$id[vicini.nt], ncol = 10) == H1$id)
round(c(same.run = quota.stessa, without.temp = quota.stessa.nt, by.chance = 1 / max(fold.B)), 3)
# temperature is the same for the whole run: with the minutes it is a fingerprint of the run.
# In random CV the neighbours of a test window are its own run, a few seconds before and after.

######## (b) The drift: the June model is wrong by more and more
err.C <- H2$fc - pred.C            # observed - predicted
err.D <- H2$fc - pred.D
round(rbind(C = tapply(err.C[, "linear"], H2$mese, mean),
            D = tapply(err.D[, "linear"], H2$mese, mean)), 1)
table(H2$mese[!duplicated(H2$id)])                # runs per month (December: only 2 so far)
# how much of the error of C is the shift of the month?
bias.mese <- ave(err.C[, "linear"], H2$mese)
quota.drift <- mean(bias.mese^2) / mean(err.C[, "linear"]^2)
round(c(mse.C = mean(err.C[, "linear"]^2), shift = mean(bias.mese^2), share = quota.drift), 2)
# control: leave one run out inside July-December (train and test from the same months)
fold.H2 <- match(H2$id, unique(H2$id))
p.H2 <- rep(NA, nrow(H2))
for (f in 1:max(fold.H2))
  p.H2[fold.H2 == f] <- predict(lm(form, data = H2[fold.H2 != f, ]), H2[fold.H2 == f, ])
rmse.H2 <- rmse(H2$fc - p.H2)
round(c(rmse.H2 = rmse.H2, extra.mse.C = mean(err.C[, "linear"]^2) - rmse.H2^2), 2)
# the extra error of C is about the shift of the month:
# July-December is not harder to predict, it is different
# mean error of each run (for the figure)
id2 <- unique(H2$id)
per.corsa <- data.frame(data = H2$data[match(id2, H2$id)],
                        C = tapply(err.C[, "linear"], H2$id, mean)[id2],
                        D = tapply(err.D[, "linear"], H2$id, mean)[id2],
                        C.forest = tapply(err.C[, "forest"], H2$id, mean)[id2])

# How long should the memory of the update be? (linear model only: fast)
finestre <- c(1, 2, 3, 4, 6, 12)                 # 12 = all the months before
err.fin <- rep(NA, length(finestre))
for (j in 1:length(finestre)){
  p <- rep(NA, nrow(H2))
  for (m in 7:12){
    train <- subset(d, mese >= m - finestre[j] & mese < m)
    p[H2$mese == m] <- predict(lm(form, data = train), H2[H2$mese == m, ])
  }
  err.fin[j] <- rmse(H2$fc - p)
}
round(rbind(months = finestre, rmse = err.fin), 2)  # old months are stale

######## (c) Temperature, a proxy of the season in January-June
# "So don't make any variable dominant" (Hoadley, quoted by Hand 2006)
b.temp <- c(H1 = unname(coef(lm(form, data = H1))["temp"]),
            H2 = unname(coef(lm(form, data = H2))["temp"]),
            within.month = unname(fixef(lmer(update(form, . ~ . + factor(mese) + (1 | id)),
                                             data = d))["temp"]))
round(b.temp, 2)
# January-June: colder = earlier in the year = less fit, so the model learns
# "cold, higher heart rate". Within the same month heat raises heart rate, as expected.
# The forest without temperature: less leak, better future
set.seed(111)
rf.nt <- randomForest(update(form, . ~ . - temp), data = H1, ntree = n.tree, mtry = mtry)
senza.temp <- c(oob = sqrt(rf.nt$mse[n.tree]), future = rmse(H2$fc - predict(rf.nt, H2)),
                future.linear = rmse(H2$fc - predict(lm(update(form, . ~ . - temp), data = H1), H2)))
round(senza.temp, 2)

######## (d) Adding time: the day of the year
H1$giorno <- as.numeric(format(H1$data, "%j"))
H2$giorno <- as.numeric(format(H2$data, "%j"))
# forest: the OOB error gets even better, the future does not
# (trees cannot extrapolate: every day of July-December looks like the end of June)
set.seed(111)
rf.t <- randomForest(update(form, . ~ . + giorno), data = H1, ntree = n.tree, mtry = mtry)
# linear model with a linear trend in time: it extrapolates the drift
lm.t <- lm(update(form, . ~ . + giorno), data = H1)
con.tempo <- c(oob.forest = sqrt(rf.t$mse[n.tree]), future.forest = rmse(H2$fc - predict(rf.t, H2)),
               slope.30.days = unname(30 * coef(lm.t)["giorno"]),
               future.linear = rmse(H2$fc - predict(lm.t, H2)))
round(con.tempo, 2)
# a linear trend is a bet that the change goes on at the same pace:
# it paid off for six months, it cannot last for ever. Updating makes no bet.

######## (e) Does tuning save the forest?
# 10-fold CV by run (each run to a random fold), smaller or larger leaves
set.seed(111)
fold.run <- sample(rep(1:10, length = max(fold.B)))[fold.B]
nodesizes <- c(5, 50, 200)       # 5 is the default for regression
err.rf <- rep(NA, length(nodesizes))
for (j in 1:length(nodesizes)){
  p <- rep(NA, nrow(H1))
  for (f in 1:10){
    set.seed(111 + f)
    p[fold.run == f] <- predict(randomForest(form, data = H1[fold.run != f, ], ntree = n.tree,
                                             mtry = mtry, nodesize = nodesizes[j]), H1[fold.run == f, ])
  }
  err.rf[j] <- rmse(H1$fc - p)
}
p.lin <- rep(NA, nrow(H1))
for (f in 1:10) p.lin[fold.run == f] <- predict(lm(form, data = H1[fold.run != f, ]), H1[fold.run == f, ])
round(c(forest = err.rf, linear = rmse(H1$fc - p.lin)), 2)
# no forest beats the linear model on new runs

# Save everything for the figures of the slides (crea_figure_slide.R)
save(d, H1, H2, fc.mese, k.values, err.knn, k.A, k.B, tab, oob, n.tree, mtry, finestra,
     sd.run, sd.e, icc, ac1, quota.stessa, quota.stessa.nt, quota.drift, rmse.H2,
     err.C, err.D, per.corsa, b.temp, senza.temp, con.tempo, finestre, err.fin, nodesizes, err.rf,
     file = "risultati_illusione.RData")

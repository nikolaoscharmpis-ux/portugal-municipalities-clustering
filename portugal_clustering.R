# Ομαδοποίηση των δήμων της Πορτογαλίας με βάση την ηλικιακή σύνθεση
# Δεδομένα: PORDATA, εκτιμήσεις πληθυσμού 2022 ανά δήμο και ηλικιακή ομάδα

library(readxl)       # ανάγνωση Excel (εκτός τάξης)
library(cluster)      # agnes, silhouette, clusGap
library(factoextra)   # fviz_nbclust, hcut
library(mclust)       # Mclust, adjustedRandIndex

file <- "PORDATA_By-age-group_1.xlsx"


# ---- Βήμα 1: Δεδομένα ----

# Φύλλο "Table": στήλη A = επίπεδο (NUTS I/II/III, Municipality), στήλη B = όνομα.
# Στήλες 2022: 4, 6, ..., 40 (Total + 18 ηλικίες). Οι στήλες του 2000 είναι όλες 0.
raw   <- read_excel(file, sheet = "Table", col_names = FALSE, .name_repair = "minimal")
level <- raw[[1]]
name  <- raw[[2]]
mun   <- which(level == "Municipality")   # 308 δήμοι

age_cols <- c("a00_04", "a05_09", "a10_14", "a15_19", "a20_24", "a25_29",
              "a30_34", "a35_39", "a40_44", "a45_49", "a50_54", "a55_59",
              "a60_64", "a65_69", "a70_74", "a75_79", "a80_84", "a85plus")
age_labels <- c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34",
                "35-39", "40-44", "45-49", "50-54", "55-59", "60-64",
                "65-69", "70-74", "75-79", "80-84", "85+")

counts <- sapply(raw[mun, seq(6, 40, by = 2)], as.numeric)
colnames(counts) <- age_cols

# Περιοχή κάθε δήμου: κρατάμε την τελευταία επικεφαλίδα NUTS I / NUTS II που συναντήσαμε
nuts1 <- nuts2 <- character(nrow(raw))
cur1 <- cur2 <- NA
for (r in seq_len(nrow(raw))) {
  if (identical(level[r], "NUTS I"))  cur1 <- name[r]
  if (identical(level[r], "NUTS II")) cur2 <- name[r]
  nuts1[r] <- cur1
  nuts2[r] <- cur2
}

# Ποσοστά (%) ως προς το άθροισμα των 18 ομάδων. Το "Total" του αρχείου
# διαφέρει κατά 1-8 άτομα λόγω στρογγυλοποίησης, οπότε δεν το χρησιμοποιούμε.
pt <- data.frame(municipality = name[mun],
                 nuts1 = nuts1[mun],
                 nuts2 = nuts2[mun],
                 population = rowSums(counts),
                 100 * counts / rowSums(counts))

# Συνοπτικοί δείκτες: μόνο για τον χαρακτηρισμό, δεν μπαίνουν στο clustering
pt$pct_0_14   <- rowSums(pt[c("a00_04", "a05_09", "a10_14")])
pt$pct_65plus <- rowSums(pt[c("a65_69", "a70_74", "a75_79", "a80_84", "a85plus")])
pt$pct_15_64  <- 100 - pt$pct_0_14 - pt$pct_65plus
pt$ageing_idx <- 100 * pt$pct_65plus / pt$pct_0_14                    # ηλικιωμένοι ανά 100 παιδιά
pt$dependency <- 100 * (pt$pct_0_14 + pt$pct_65plus) / pt$pct_15_64  # εξαρτώμενοι ανά 100 ηλικίας 15-64

# Εισόδημα (4ο φύλλο): "//" = δεν δίνεται (10 πολύ μικροί δήμοι).
# Ταίριασμα με το όνομα (merge), γιατί η σειρά των δήμων διαφέρει στα δύο φύλλα.
inc <- read_excel(file, sheet = 4, col_names = FALSE, .name_repair = "minimal",
                  na = c("", "//"))
inc <- inc[which(inc[[2]] == "Município"), ]
pt  <- merge(pt, data.frame(municipality = chartr("()", "[]", inc[[3]]),  # "(R.A.A.)" -> "[R.A.A.]"
                            income_pc = as.numeric(inc[[7]]),             # κατά κεφαλήν εισόδημα (€)
                            gini      = as.numeric(inc[[31]])),           # Gini 2022 (%)
             by = "municipality", all.x = TRUE, sort = FALSE)

stopifnot(nrow(pt) == 308, !anyNA(pt[age_cols]))

# Δεδομένα του clustering: μόνο τα 18 ηλικιακά ποσοστά
X <- pt[age_cols]
rownames(X) <- pt$municipality


# ---- Βήμα 2: Εξερεύνηση και προετοιμασία ----

# Ηλικιακό προφίλ: μέσος δήμος, ο πιο νέος και ο πιο γερασμένος
i_young <- which.min(pt$pct_65plus)
i_old   <- which.max(pt$pct_65plus)
plot(1:18, colMeans(X), type = "b", pch = 19, lwd = 2, xaxt = "n",
     ylim = range(X[c(i_young, i_old), ]),
     xlab = "Ηλικιακή ομάδα", ylab = "% του πληθυσμού",
     main = "Ηλικιακό προφίλ: μέσος, πιο νέος και πιο γερασμένος δήμος")
axis(1, at = 1:18, labels = age_labels, las = 2)
lines(1:18, unlist(X[i_young, ]), type = "b", col = "darkgreen", lwd = 2)
lines(1:18, unlist(X[i_old, ]),   type = "b", col = "firebrick", lwd = 2)
legend("topleft", bty = "n", lwd = 2, col = c("black", "darkgreen", "firebrick"),
       legend = c("Μέσος όρος 308 δήμων", pt$municipality[i_young], pt$municipality[i_old]))

# Οι μεγάλες ηλικίες διαφέρουν ~3 φορές περισσότερο -> χωρίς scale θα κυριαρχούσαν
sds <- sapply(X, sd)
barplot(sds, names.arg = age_labels, las = 2, ylab = "Τυπική απόκλιση",
        main = "Διασπορά κάθε ηλικιακής ομάδας ανάμεσα στους δήμους")
Xs <- scale(X)

# Τα ποσοστά αθροίζουν στο 100: ο πίνακας συνδιακύμανσης έχει βαθμό 17 (ιδιάζων),
# άρα δεν αντιστρέφεται -> πρόβλημα για το mclust, όχι για Ward/K-means
qr(cov(X))$rank

# PCA: PC1 = άξονας "γερασμένοι <-> νέοι" (~72%), PC2 = "φούσκωμα" στα 50-64
pca <- prcomp(X, scale. = TRUE)
if (cor(pca$x[, 1], pt$pct_65plus) > 0) {    # πρόσημο: θετικό PC1 = νέος δήμος
  pca$x[, 1]        <- -pca$x[, 1]
  pca$rotation[, 1] <- -pca$rotation[, 1]
}
summary(pca)$importance[, 1:6]
round(pca$rotation[, 1:2], 2)

xlab_pc1 <- "PC1 (γηραιότεροι — νεότεροι)"
plot(pca$x[, 1:2], pch = 19, xlab = xlab_pc1, ylab = "PC2",
     col = c("Continente" = "grey40", "Região Autónoma dos Açores" = "royalblue",
             "Região Autónoma da Madeira" = "orange")[pt$nuts1],
     main = "Οι δήμοι στις δύο πρώτες κύριες συνιστώσες")
legend("topleft", bty = "n", pch = 19, col = c("grey40", "royalblue", "orange"),
       legend = c("Ηπειρωτική χώρα", "Αζόρες", "Μαδέρα"))

# Για το mclust: 5 πρώτες συνιστώσες (~92% της πληροφορίας, ασυσχέτιστες)
Z <- pca$x[, 1:5]


# ---- Βήμα 3: Πόσες ομάδες; ----
set.seed(2026)

# Μία κορυφή στο PC1 -> οι δήμοι είναι συνεχές, όχι χωριστές ομάδες
hist(pca$x[, 1], breaks = 30, freq = FALSE, col = "grey85", border = "white",
     xlab = xlab_pc1, ylab = "Πυκνότητα", main = "Κατανομή των δήμων στο PC1")
lines(density(pca$x[, 1]), lwd = 2)

# Ποιο linkage; Το single/average "αλυσιδώνουν" (μία τεράστια ομάδα), το Ward όχι
d <- dist(Xs)
sapply(c("average", "single", "complete", "ward"), function(m) agnes(Xs, method = m)$ac)
sapply(c("single", "average", "complete", "ward.D2"),
       function(m) sort(table(cutree(hclust(d, method = m), k = 4)), decreasing = TRUE))

# Ward (ward.D2 = σωστός Ward για Ευκλείδειες αποστάσεις)
hw <- hclust(d, method = "ward.D2")
plot(hw, labels = FALSE, hang = -1, xlab = "", sub = "",
     main = "Δενδρόγραμμα (Ward)", ylab = "Ύψος συνένωσης")
rect.hclust(hw, k = 2, border = c("firebrick", "darkgreen"))

# Μεγάλο άλμα στο ύψος = φυσικό σημείο κοπής (εδώ: 73 -> 33, δηλαδή K = 2)
heights <- rev(hw$height)[1:15]
plot(1:15, heights, type = "b", pch = 19, xaxt = "n",
     xlab = "Αριθμός ομάδων", ylab = "Ύψος συνένωσης", main = "Ward: ύψη των τελευταίων συνενώσεων")
axis(1, at = 1:15, labels = 2:16)

# Elbow, silhouette, gap
print(fviz_nbclust(Xs, kmeans, method = "wss", k.max = 10, nstart = 25) +
        ggtitle("Elbow: K-means"))
print(fviz_nbclust(Xs, kmeans, method = "silhouette", k.max = 10, nstart = 25) +
        ggtitle("Μέσο silhouette: K-means"))
print(fviz_nbclust(Xs, hcut, hc_method = "ward.D2", method = "silhouette", k.max = 10) +
        ggtitle("Μέσο silhouette: Ward"))

# Gap με τον κανόνα των διαφανειών: μικρότερο k με Gap(k) >= Gap(k+1) - s(k+1).
# (Το fviz_gap_stat υπολογίζει τον κανόνα διαφορετικά, γι' αυτό plot του cluster.)
gap <- clusGap(Xs, FUN = kmeans, nstart = 25, iter.max = 50, K.max = 10, B = 100)
k_gap <- maxSE(gap$Tab[, "gap"], gap$Tab[, "SE.sim"], method = "Tibs2001SEmax")
plot(gap, main = "Gap statistic: K-means", xlab = "Αριθμός ομάδων k")
abline(v = k_gap, lty = 2)

# Όλα τα κριτήρια σε έναν πίνακα
K <- 2:8
km_fits <- lapply(K, function(k) kmeans(Xs, k, nstart = 25, iter.max = 50))
choice <- data.frame(
  K          = K,
  sil_kmeans = sapply(km_fits, function(f) mean(silhouette(f$cluster, d)[, 3])),
  sil_ward   = sapply(K, function(k) mean(silhouette(cutree(hw, k), d)[, 3])),
  SSB_TSS    = sapply(km_fits, function(f) f$betweenss / f$totss),
  gap        = gap$Tab[K, "gap"]
)
round(choice, 3)
# Απόφαση: K = 2 κύρια λύση, K = 4 για πιο λεπτομερή περιγραφή και σύγκριση με mclust


# ---- Βήμα 4: Ward και K-means με K = 2 και K = 4 ----
set.seed(2026)
km2 <- kmeans(Xs, centers = 2, nstart = 50, iter.max = 50)
km4 <- kmeans(Xs, centers = 4, nstart = 50, iter.max = 50)

# Κοινή αρίθμηση ομάδων για όλες τις μεθόδους: 1 = πιο νέα, ..., K = πιο γερασμένη
relabel <- function(cl) {
  means_65 <- tapply(pt$pct_65plus, cl, mean)   # μέσο % 65+ κάθε ομάδας
  ord <- order(means_65)                         # ομάδες από την πιο νέα στην πιο γερασμένη
  match(cl, ord)                                 # νέος αριθμός = θέση στη σειρά
}
ward2 <- relabel(cutree(hw, 2));  ward4 <- relabel(cutree(hw, 4))
kmc2  <- relabel(km2$cluster);    kmc4  <- relabel(km4$cluster)

pal2 <- c("darkgreen", "firebrick")
pal4 <- c("darkgreen", "yellowgreen", "orange", "firebrick")

# Οι ομάδες είναι "φέτες" κατά μήκος του PC1
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
plot(pca$x[, 1:2], col = pal2[ward2], pch = 19, cex = 0.7, main = "Ward, K = 2",    xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal2[kmc2],  pch = 19, cex = 0.7, main = "K-means, K = 2", xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal4[ward4], pch = 19, cex = 0.7, main = "Ward, K = 4",    xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal4[kmc4],  pch = 19, cex = 0.7, main = "K-means, K = 4", xlab = xlab_pc1, ylab = "PC2")
par(mfrow = c(1, 1))

# Ποιότητα: silhouette ανά δήμο
sil_w2 <- silhouette(ward2, d);  sil_k2 <- silhouette(kmc2, d)
sil_w4 <- silhouette(ward4, d);  sil_k4 <- silhouette(kmc4, d)
par(mfrow = c(1, 2))
plot(sil_k2, border = NA, col = pal2, main = "Silhouette: K-means, K = 2")
plot(sil_k4, border = NA, col = pal4, main = "Silhouette: K-means, K = 4")
par(mfrow = c(1, 1))

# SSB/TSS = ποσοστό της συνολικής διακύμανσης που εξηγούν οι ομάδες
ssb_tss <- function(cl) {
  sse <- sum(sapply(unique(cl), function(g) sum(scale(Xs[cl == g, ], scale = FALSE)^2)))
  1 - sse / sum(scale(Xs, scale = FALSE)^2)
}
sils <- list(sil_w2, sil_k2, sil_w4, sil_k4)
quality <- data.frame(
  solution   = c("Ward K=2", "K-means K=2", "Ward K=4", "K-means K=4"),
  silhouette = round(sapply(sils, function(s) mean(s[, 3])), 3),
  negative_s = sapply(sils, function(s) sum(s[, 3] < 0)),        # δήμοι πιο κοντά σε άλλη ομάδα
  SSB_TSS    = round(sapply(list(ward2, kmc2, ward4, kmc4), ssb_tss), 3)
)
quality

# Συμφωνία Ward - K-means
table(Ward = ward2, Kmeans = kmc2)
table(Ward = ward4, Kmeans = kmc4)
c(ARI_K2 = adjustedRandIndex(ward2, kmc2), ARI_K4 = adjustedRandIndex(ward4, kmc4))

# Οι δήμοι όπου διαφωνούν βρίσκονται στη μέση του PC1 (στο "σύνορο")
disagree <- ward2 != kmc2
sum(disagree)
range(pca$x[disagree, 1])


# ---- Βήμα 5: Model-based clustering (mclust) στις 5 PCs ----
# Στο mclust: BIC = 2logL - m log n, άρα μεγαλύτερο BIC = καλύτερο μοντέλο.
mc  <- Mclust(Z, G = 1:9)     # 14 τύποι πίνακα Σ x 9 τιμές του G
summary(mc)
summary(mc$BIC)               # VEI,4 και VEI,2 σχεδόν ισόπαλα
plot(mc, what = "BIC")
mc2 <- Mclust(Z, G = 2)       # για σύγκριση με το K = 2

mcl  <- relabel(mc$classification)
mcl2 <- relabel(mc2$classification)
table(mcl);  table(mcl2)

# Αβεβαιότητα = 1 - μέγιστη εκ των υστέρων πιθανότητα
c(G2 = sum(mc2$uncertainty > 0.2), G4 = sum(mc$uncertainty > 0.2))   # δήμοι με βεβαιότητα < 80%

pal_mc2 <- c("grey40", "purple")
pal_mc4 <- c("royalblue", "yellowgreen", "purple", "firebrick")
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
plot(pca$x[, 1:2], col = pal_mc2[mcl2], pch = 19, cex = 0.4 + 3 * mc2$uncertainty,
     main = "mclust, G = 2 (μεγάλη τελεία = αβέβαιος)", xlab = xlab_pc1, ylab = "PC2")
legend("bottomleft", bty = "n", pch = 19, col = pal_mc2, legend = paste("ομάδα", 1:2), cex = 0.8)
plot(pca$x[, 1:2], col = pal_mc4[mcl], pch = 19, cex = 0.4 + 3 * mc$uncertainty,
     main = paste0("mclust, G = ", mc$G, " (", mc$modelName, ")"), xlab = xlab_pc1, ylab = "PC2")
legend("bottomleft", bty = "n", pch = 19, col = pal_mc4, legend = paste("ομάδα", 1:4), cex = 0.8)
par(mfrow = c(1, 1))

# Σταθερότητα: αλλάζει η επιλογή αν δώσουμε 2, ..., 6 PCs;
stability <- data.frame()
for (q in 2:6) {
  m <- Mclust(pca$x[, 1:q], G = 1:9, verbose = FALSE)
  b <- summary(m$BIC)                    # τα 3 καλύτερα μοντέλα
  stability <- rbind(stability, data.frame(PCs = q, best_G = m$G, second = names(b)[2],
                                           BIC_gap = round(unname(b[1] - b[2]), 1)))
}
stability

# Συμφωνία με Ward / K-means
table(mclust = mcl, Kmeans = kmc4)
c(mclust2_vs_Ward2   = adjustedRandIndex(mcl2, ward2),
  mclust2_vs_Kmeans2 = adjustedRandIndex(mcl2, kmc2),
  mclust4_vs_Ward4   = adjustedRandIndex(mcl,  ward4),
  mclust4_vs_Kmeans4 = adjustedRandIndex(mcl,  kmc4))

# Silhouette του mclust (ευνοεί στρογγυλές ομάδες ίδιου μεγέθους, άρα "αδικεί" το mclust)
c(G2 = mean(silhouette(mcl2, d)[, 3]), G4 = mean(silhouette(mcl, d)[, 3]))


# ---- Βήμα 6: Χαρακτηρισμός των ομάδων ----

# Ταυτότητα κάθε ομάδας
profile_table <- function(cl) {
  data.frame(
    n_municip  = as.vector(table(cl)),
    population = round(tapply(pt$population, cl, sum) / 1000),   # χιλιάδες
    pop_median = round(tapply(pt$population, cl, median) / 1000, 1),  # διάμεσος πληθυσμός δήμου (χιλ.)
    pct_0_14   = round(tapply(pt$pct_0_14,   cl, mean), 1),
    pct_15_64  = round(tapply(pt$pct_15_64,  cl, mean), 1),
    pct_65plus = round(tapply(pt$pct_65plus, cl, mean), 1),
    ageing_idx = round(tapply(pt$ageing_idx, cl, median)),
    dependency = round(tapply(pt$dependency, cl, median)),
    income_pc  = round(tapply(pt$income_pc,  cl, median)),
    gini       = round(tapply(pt$gini,       cl, median, na.rm = TRUE), 1)
  )
}
profile_table(kmc2)
profile_table(kmc4)
profile_table(mcl)

# Ηλικιακό προφίλ κάθε ομάδας
prof_k4  <- aggregate(X, by = list(cl = kmc4), FUN = mean)[, -1]
prof_mc4 <- aggregate(X, by = list(cl = mcl),  FUN = mean)[, -1]
par(mfrow = c(1, 2), mar = c(5, 4, 3, 1))
matplot(t(prof_k4), type = "b", lty = 1, pch = 19, lwd = 2, col = pal4, xaxt = "n",
        xlab = "", ylab = "% του πληθυσμού", main = "K-means, K = 4: ηλικιακά προφίλ")
axis(1, at = 1:18, labels = age_labels, las = 2)
legend("topleft", bty = "n", lwd = 2, col = pal4, legend = paste("ομάδα", 1:4), cex = 0.8)
matplot(t(prof_mc4), type = "b", lty = 1, pch = 19, lwd = 2, col = pal_mc4, xaxt = "n",
        xlab = "", ylab = "% του πληθυσμού", main = "mclust, G = 4: ηλικιακά προφίλ")
axis(1, at = 1:18, labels = age_labels, las = 2)
legend("topleft", bty = "n", lwd = 2, col = pal_mc4, legend = paste("ομάδα", 1:4), cex = 0.8)
par(mfrow = c(1, 1))

# Πού βρίσκονται (% των δήμων κάθε ομάδας ανά περιοχή)
round(100 * prop.table(table(kmc2, pt$nuts2), margin = 1))
round(100 * prop.table(table(kmc4, pt$nuts2), margin = 1))
round(100 * prop.table(table(mcl,  pt$nuts2), margin = 1))

# Εισόδημα ανά ομάδα + Kruskal-Wallis (μη παραμετρικό: διαφέρουν οι ομάδες;)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
boxplot(pt$income_pc ~ kmc4, col = pal4,    xlab = "Ομάδα", ylab = "Εισόδημα κατά κεφαλήν (€)", main = "K-means, K = 4")
boxplot(pt$income_pc ~ mcl,  col = pal_mc4, xlab = "Ομάδα", ylab = "Εισόδημα κατά κεφαλήν (€)", main = "mclust, G = 4")
par(mfrow = c(1, 1))
kruskal.test(pt$income_pc ~ factor(kmc4))
kruskal.test(pt$income_pc ~ factor(mcl))
# Όσο πιο "νέος" ο δήμος (μεγαλύτερη PC1), τόσο υψηλότερο το εισόδημα;
cor.test(pca$x[, 1], pt$income_pc, method = "spearman", exact = FALSE)

# Τυπικοί δήμοι: K-means = πιο κοντά στο κέντρο, mclust = πιο βέβαιοι
dist_to_centre <- sqrt(rowSums((Xs - km4$centers[km4$cluster, ])^2))
for (g in 1:4) {
  i <- which(kmc4 == g)
  cat("K-means", g, ":", pt$municipality[i][order(dist_to_centre[i])][1:5], "\n")
}
for (g in 1:4) {
  i <- which(mcl == g)
  cat("mclust ", g, ":", pt$municipality[i][order(mc$uncertainty[i])][1:5], "\n")
}


# ---- Βήμα 7: Διαγράμματα της αναφοράς (αποθήκευση σε PDF) ----
# Ελληνικά στους τίτλους και κόμμα για υποδιαστολή. Το cairo_pdf αποδίδει σωστά τα ελληνικά.
dir.create("figures", showWarnings = FALSE)
op <- options(OutDec = ",")
save_pdf <- function(file, w = 8, h = 4.5) cairo_pdf(file.path("figures", file), width = w, height = h)

# Διάγραμμα 1: ηλικιακό προφίλ μέσου, πιο νέου και πιο γερασμένου δήμου
save_pdf("d1_profiles_example.pdf", h = 4.2)
par(mar = c(4.5, 4.5, 1, 1))
plot(1:18, colMeans(X), type = "b", pch = 19, lwd = 2, xaxt = "n",
     ylim = range(X[c(i_young, i_old), ]), xlab = "", ylab = "% του πληθυσμού του δήμου")
axis(1, at = 1:18, labels = age_labels, las = 2)
lines(1:18, unlist(X[i_young, ]), type = "b", col = "darkgreen", lwd = 2)
lines(1:18, unlist(X[i_old, ]),   type = "b", col = "firebrick", lwd = 2)
legend("topleft", bty = "n", lwd = 2, col = c("black", "darkgreen", "firebrick"),
       legend = c("Μέσος όρος των 308 δήμων", "Ribeira Grande (ο πιο νέος)", "Alcoutim (ο πιο γερασμένος)"))
dev.off()

# Διάγραμμα 2: οι δήμοι στις δύο πρώτες συνιστώσες και η κατανομή τους στην PC1
save_pdf("d2_pca_continuum.pdf", h = 4)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
plot(pca$x[, 1:2], pch = 19, cex = 0.7, xlab = xlab_pc1, ylab = "PC2",
     col = c("Continente" = "grey40", "Região Autónoma dos Açores" = "royalblue",
             "Região Autónoma da Madeira" = "orange")[pt$nuts1], main = "(α)")
legend("topleft", bty = "n", pch = 19, cex = 0.8, col = c("grey40", "royalblue", "orange"),
       legend = c("Ηπειρωτική χώρα", "Αζόρες", "Μαδέρα"))
hist(pca$x[, 1], breaks = 30, freq = FALSE, col = "grey85", border = "white",
     xlab = xlab_pc1, ylab = "Πυκνότητα", main = "(β)")
lines(density(pca$x[, 1]), lwd = 2)
dev.off()

# Διάγραμμα 3: ομάδες Ward και K-means πάνω στις δύο πρώτες συνιστώσες
save_pdf("d3_clusters_pca.pdf", h = 6.5)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 2, 1))
plot(pca$x[, 1:2], col = pal2[ward2], pch = 19, cex = 0.6, main = "Ward, K = 2",    xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal2[kmc2],  pch = 19, cex = 0.6, main = "K-μέσων, K = 2", xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal4[ward4], pch = 19, cex = 0.6, main = "Ward, K = 4",    xlab = xlab_pc1, ylab = "PC2")
plot(pca$x[, 1:2], col = pal4[kmc4],  pch = 19, cex = 0.6, main = "K-μέσων, K = 4", xlab = xlab_pc1, ylab = "PC2")
dev.off()

# Διάγραμμα 4: mclust, ομάδες και αβεβαιότητα
save_pdf("d4_mclust_uncertainty.pdf", h = 4.2)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
plot(pca$x[, 1:2], col = pal_mc2[mcl2], pch = 19, cex = 0.4 + 3 * mc2$uncertainty,
     main = "(α) G = 2", xlab = xlab_pc1, ylab = "PC2")
legend("bottomleft", bty = "n", pch = 19, col = pal_mc2, cex = 0.8, legend = c("ομάδα 1: πυρήνας", "ομάδα 2: ιδιόμορφοι"))
plot(pca$x[, 1:2], col = pal_mc4[mcl], pch = 19, cex = 0.4 + 3 * mc$uncertainty,
     main = "(β) G = 4", xlab = xlab_pc1, ylab = "PC2")
legend("bottomleft", bty = "n", pch = 19, col = pal_mc4, cex = 0.8, legend = paste("ομάδα", 1:4))
dev.off()

# Διάγραμμα 5: ηλικιακά προφίλ των ομάδων
save_pdf("d5_cluster_profiles.pdf", h = 4.2)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
matplot(t(prof_k4), type = "b", lty = 1, pch = 19, lwd = 2, col = pal4, xaxt = "n",
        xlab = "", ylab = "% του πληθυσμού", main = "(α) K-μέσων, K = 4")
axis(1, at = 1:18, labels = age_labels, las = 2)
legend("topleft", bty = "n", lwd = 2, col = pal4, legend = paste("ομάδα", 1:4), cex = 0.8)
matplot(t(prof_mc4), type = "b", lty = 1, pch = 19, lwd = 2, col = pal_mc4, xaxt = "n",
        xlab = "", ylab = "% του πληθυσμού", main = "(β) mclust, G = 4")
axis(1, at = 1:18, labels = age_labels, las = 2)
legend("topleft", bty = "n", lwd = 2, col = pal_mc4, legend = paste("ομάδα", 1:4), cex = 0.8)
dev.off()

# Διάγραμμα 6: εισόδημα ανά ομάδα
save_pdf("d6_income.pdf", h = 4)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
boxplot(pt$income_pc / 1000 ~ kmc4, col = pal4, xlab = "Ομάδα",
        ylab = "Εισόδημα κατά κεφαλήν (χιλ. €)", main = "(α) K-μέσων, K = 4")
boxplot(pt$income_pc / 1000 ~ mcl, col = pal_mc4, xlab = "Ομάδα",
        ylab = "Εισόδημα κατά κεφαλήν (χιλ. €)", main = "(β) mclust, G = 4")
dev.off()

# Παράρτημα Α1: δενδρόγραμμα και ύψη συνένωσης
save_pdf("a1_dendrogram.pdf", h = 4)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))
plot(hw, labels = FALSE, hang = -1, xlab = "", sub = "", main = "(α) Δενδρόγραμμα", ylab = "Ύψος συνένωσης")
rect.hclust(hw, k = 2, border = c("firebrick", "darkgreen"))
plot(1:15, heights, type = "b", pch = 19, xaxt = "n", main = "(β) Ύψη τελευταίων συνενώσεων",
     xlab = "Αριθμός ομάδων", ylab = "Ύψος συνένωσης")
axis(1, at = 1:15, labels = 2:16)
dev.off()

# Παράρτημα Α2: κριτήρια επιλογής του K
save_pdf("a2_choose_k.pdf", h = 3.6)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 2, 1))
plot(1:8, c(km2$totss, sapply(km_fits, function(f) f$tot.withinss)), type = "b", pch = 19,
     xlab = "Αριθμός ομάδων K", ylab = "Άθροισμα τετραγώνων εντός ομάδων", main = "(α) Αγκώνας")
matplot(K, choice[, c("sil_kmeans", "sil_ward")], type = "b", pch = 19, lty = 1, col = c("black", "grey55"),
        xlab = "Αριθμός ομάδων K", ylab = "Μέσο silhouette", main = "(β) Silhouette")
legend("topright", bty = "n", lty = 1, pch = 19, col = c("black", "grey55"), legend = c("K-μέσων", "Ward"))
g <- gap$Tab[, "gap"]; s <- gap$Tab[, "SE.sim"]
plot(1:10, g, type = "b", pch = 19, ylim = range(g - s, g + s),
     xlab = "Αριθμός ομάδων K", ylab = "Gap", main = "(γ) Στατιστικό Gap")
arrows(1:10, g - s, 1:10, g + s, angle = 90, code = 3, length = 0.03)
abline(v = k_gap, lty = 2)
dev.off()

# Παράρτημα Α3: BIC των μοντέλων του mclust
save_pdf("a3_mclust_bic.pdf", h = 4.5)
plot(mc$BIC, xlab = "Αριθμός ομάδων G", ylab = "BIC")
dev.off()

# Παράρτημα Α4: silhouette ανά δήμο (K-μέσων)
save_pdf("a4_silhouette.pdf", h = 4.5)
par(mfrow = c(1, 2), mar = c(4.5, 2, 2, 1))
plot(sil_k2, border = NA, col = pal2, main = "(α) K = 2", xlab = "Πλάτος silhouette s(i)",
     sub = "", do.n.k = FALSE, do.clus.stat = FALSE)
plot(sil_k4, border = NA, col = pal4, main = "(β) K = 4", xlab = "Πλάτος silhouette s(i)",
     sub = "", do.n.k = FALSE, do.clus.stat = FALSE)
dev.off()

# Παράρτημα Α5: διασπορά κάθε ηλικιακής ομάδας
save_pdf("a5_sd.pdf", h = 3.6)
par(mar = c(4.5, 4.5, 1, 1))
barplot(sds, names.arg = age_labels, las = 2, ylab = "Τυπική απόκλιση (ποσ. μονάδες)")
dev.off()

options(op)

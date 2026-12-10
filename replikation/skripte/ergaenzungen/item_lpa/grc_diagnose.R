# G3/M2 auf Einzelitems, Griechenland 2019. Diagnose mit der im Raster
# verwendeten hierarchischen Initialisierung und unveränderten Daten.
suppressPackageStartupMessages(library(mclust))
itemdaten <- readRDS(file.path(arbeit, "GRC_2019/itemdaten.rds"))
referenz <- readRDS(file.path(lauf, "referenz/lpa/twostep_measurement_bundle_GRC_2019.rds"))
X <- itemdaten$X
stopifnot(nrow(X) == 1108, ncol(X) == 14, referenz$classes == 3,
          referenz$model_name_mclust == "VVI",
          setequal(itemdaten$respondent_id, referenz$respondent_ids_step1))

set.seed(20262301L)
standard <- mclustBIC(X, G = 3, modelNames = "VVI", verbose = FALSE, warn = FALSE)
start <- unmap(as.vector(hclass(attr(standard, "initialization")$hcPairs, 3)))
stufen <- lapply(1:4, function(i) {
  me(X, "VVI", z = start, control = emControl(itmax = c(i, 500L)), warn = FALSE)
})
codes <- vapply(stufen, function(fit) as.integer(attr(fit, "returnCode")), integer(1))
stopifnot(attr(standard, "returnCodes")[1, 1] == -3L, identical(codes, c(1L, 1L, 1L, -3L)))

# Bei Erreichen der Iterationsgrenze gibt mclust die Zwischenparameter aus.
# Beim Abbruch im 4. Schritt gibt es keine Parameter mehr zurück.
item <- "corruption_widespread_rev"
j <- match(item, colnames(X))
gruppe <- 2L   # Nummer im hierarchischen Start; kein Profilname aus Kapitel 8.
tabelle <- do.call(rbind, lapply(1:3, function(i) {
  schritt <- stufen[[i]]
  data.frame(schritt = i, quelle = "mclust", mclust_code = codes[i],
             komponente = gruppe, item = "POPU4",
             summe_zugehoerigkeitsgewichte = nrow(X) * schritt$parameters$pro[gruppe],
             mittel = schritt$parameters$mean[j, gruppe],
             varianz = schritt$parameters$variance$sigma[j, j, gruppe])
}))
# Die posterioren Gewichte des 3. E-Schritts bestimmen für alle 42 Varianzen
# den nächsten M-Schritt. Zentrierte Quadrate vermeiden Auslöschung nahe x = 1.
z <- stufen[[3]]$z
summen <- colSums(z)
mittel <- sweep(crossprod(X, z), 2, summen, "/")
varianzen <- sapply(seq_len(ncol(z)), function(k) {
  abstand <- sweep(X, 2, mittel[, k])
  colSums(abstand^2 * z[, k]) / summen[k]
})
stopifnot(sum(varianzen < 1e-6) == 1L, varianzen[j, gruppe] < 1e-200)
tabelle <- rbind(tabelle, data.frame(
  schritt = 4L, quelle = "M-Schritt aus vorherigen Posterioren", mclust_code = codes[4],
  komponente = gruppe, item = "POPU4", summe_zugehoerigkeitsgewichte = summen[gruppe],
  mittel = mittel[j, gruppe], varianz = varianzen[j, gruppe]))
write.csv(tabelle, file.path(ausgabe, "grc_m2_standardstart.csv"), row.names = FALSE)

print(tabelle, row.names = FALSE)
print(table(POPU4 = X[, j]))
print(table(modal_nach_schritt_3 = max.col(z, ties.method = "first")))
print(apply(referenz$measurement_data_step1, 2, function(x) length(unique(round(x, 8)))))
print(apply(referenz$covariance, 3, diag))

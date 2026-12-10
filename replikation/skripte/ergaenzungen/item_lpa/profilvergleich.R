# Deskriptive Profilmittel und Übergänge zwischen beiden modalen Zuordnungen.
item_map <- read.csv(file.path(programme, "itemkuerzel.csv"))
model_number <- c(EEI = 1L, VVI = 2L, EEE = 3L, VVV = 6L)
main_colors <- c(
  # AUT_2017
  "exklusionistisch und anti-elitär geneigte Grauzone" = "#999999",
  "anti-anti-elitäre Minimalpragmatiker" = "#56B4E9",
  "anti-exklusionistische Minimalpragmatiker" = "#0072B2",
  "anti-elitäre und exklusionistische Minimalpragmatiker" = "#E69F00",

  # DEU_2021
  "anti-populistische Pragmatiker" = "#009E73",
  "exklusionistisch neigende Populisten" = "#D55E00",
  "pragmatisch geneigte Grauzone" = "#999999",

  # GRC_2019
  "Pragmatisten" = "#009E73",
  "populistisch geneigte Grauzone" = "#999999",
  "exklusionistisch geneigte und anti-pragmatische Populisten" = "#E69F00"
)
item_colors <- c("#34586B", "#A45E3F", "#56854F", "#825C95", "#997330")


extract <- function(study) {
  main <- readRDS(file.path(lauf, "referenz/lpa",
                            paste0("twostep_measurement_bundle_", study, ".rds")))
  item_data <- readRDS(file.path(arbeit, study, "itemdaten.rds"))
  chosen <- readRDS(file.path(arbeit, study, "beste_loesung.rds"))
  X <- item_data$X
  ids <- as.character(item_data$respondent_id)
  reference_ids <- as.character(main$respondent_ids_step1)
  stopifnot(!anyDuplicated(ids), !anyDuplicated(reference_ids), setequal(ids, reference_ids))
  order_main <- match(ids, reference_ids)
  main_class <- main$classification_step1[order_main]
  titles <- unname(main$class_labels)
  groups <- lapply(seq_along(titles), function(j) which(main_class == j))
  main_scores <- main$measurement_data_step1[order_main, , drop = FALSE]
  main_dim <- vapply(groups, function(rows) colMeans(main_scores[rows, , drop = FALSE]),
                     numeric(ncol(main_scores)))
  main_item <- vapply(groups, function(rows) colMeans(X[rows, , drop = FALSE]), numeric(ncol(X)))

  codes <- item_map[item_map$item %in% colnames(X), ]
  dimensions <- colnames(main_scores)
  blocks <- match(codes$dimension, c("Exklusionistisch", "Populistisch", "Pragmatisch"))
  stopifnot(setequal(codes$item, colnames(X)), !anyNA(blocks), !anyDuplicated(codes$kuerzel))
  aggregate_means <- function(mat) {
    t(vapply(seq_along(dimensions), function(i) {
      colMeans(mat[codes$item[blocks == i], , drop = FALSE])
    }, numeric(ncol(mat))))
  }
  # Kapitel 8 exportiert seine ungewichteten Profilmittel auf drei Nachkommastellen.
  published <- read.csv(file.path(lauf, "outputs/tables/tidylpa_scaled_midpoint/plots",
                                  paste0("lpa_summary_", study, "_unweighted.csv")))
  published <- published[order(published$lpa_class), ]
  reference_means <- t(as.matrix(published[paste0(dimensions, "_mean")]))
  stopifnot(identical(published$lpa_class, seq_along(titles)),
            identical(published$class_label, titles), identical(published$n, lengths(groups)),
            all(round(main_dim, 3) == reference_means),
            max(abs(aggregate_means(main_item) - main_dim)) < 1e-9)
  pack <- function(panel, model, dim_means, item_means, counts, names_profile, colors) {
    profile_count <- ncol(item_means)
    stopifnot(length(counts) == profile_count, all(counts > 0), sum(counts) == length(ids),
              setequal(rownames(item_means), codes$item), all(abs(item_means) <= 1+1e-7))
    means <- rbind(dim_means, item_means[codes$item, , drop = FALSE])
    labels <- c(dimensions, codes$kuerzel)
    do.call(rbind, lapply(seq_len(profile_count), function(j) {
      data.frame(land = study, panel, modell = unname(model), G = profile_count,
                 profil = j, bezeichnung = names_profile[j], n = counts[j], anteil = counts[j] / length(ids),
                 ebene = rep(c("Dimension", "Item"), c(length(dimensions), nrow(codes))),
                 dimension = c(dimensions, dimensions[blocks]), kuerzel = labels,
                 mittel = as.numeric(means[,j]), farbe = unname(colors[j]), row.names = NULL)
    }))
  }
  stopifnot(all(titles %in% names(main_colors)))
  doc <- pack("A", main$model_number_tidyLPA, main_dim, main_item,
              lengths(groups), titles, main_colors[titles])
  fit_ids <- as.character(chosen$respondent_id)
  stopifnot(!anyDuplicated(fit_ids), setequal(fit_ids, ids))
  means <- chosen$means
  if (!is.null(chosen$posterior)) {
    stopifnot(dim(chosen$posterior) == c(length(ids), ncol(means)), max(abs(rowSums(chosen$posterior)-1)) < 1e-7)
    cl <- max.col(chosen$posterior, ties.method = "first")
  } else {
    cl <- chosen$class
  }
  stopifnot(length(cl) == length(ids), all(cl %in% seq_len(ncol(means))))
  counts <- tabulate(cl, nbins = ncol(means))
  ix <- order(-counts, seq_along(counts))
  model <- unname(model_number[[as.character(chosen$spec$model)]])
  stopifnot(model %in% model_number, ncol(means) == chosen$spec$k)
  ordered_means <- means[, ix, drop = FALSE]
  item_profiles <- pack("B", model, aggregate_means(ordered_means), ordered_means,
                        counts[ix], paste0("P", seq_along(ix)), item_colors)
  rbind(doc, item_profiles)
}


profilwerte <- do.call(rbind, lapply(studies, extract))
write.csv(profilwerte, file.path(ausgabe, "auswahl_profilwerte.csv"), row.names = FALSE)
profilwerte <- unique(profilwerte[c("land", "panel", "profil", "bezeichnung", "n", "farbe")])
auswahl <- read.csv(file.path(arbeit, "finale_auswahl.csv"))
auswahl <- subset(auswahl, role == "haupt")

zuordnungen <- function(studie) {
  a <- readRDS(file.path(lauf, "referenz", "lpa",
                         paste0("twostep_measurement_bundle_", studie, ".rds")))
  b <- readRDS(file.path(arbeit, studie, "beste_loesung.rds"))
  ziel <- auswahl[auswahl$study == studie, ]
  ids_a <- as.character(a$respondent_ids_step1)
  ids_b <- as.character(b$respondent_id)
  stopifnot(nrow(ziel) == 1L, length(ids_a) == ziel$N, length(ids_b) == ziel$N,
            !anyNA(ids_a), !anyNA(ids_b), !anyDuplicated(ids_a), !anyDuplicated(ids_b),
            setequal(ids_a, ids_b), length(a$classification_step1) == length(ids_a),
            abs(b$spec$bic - ziel$BIC) < 1e-6,
            nrow(b$posterior) == length(ids_b), ncol(b$posterior) == ziel$G,
            all(is.finite(b$posterior)), max(abs(rowSums(b$posterior) - 1)) < 1e-7)
  gruppe_a <- a$classification_step1[match(ids_b, ids_a)]
  gruppe_b <- max.col(b$posterior, ties.method = "first")
  n_b <- tabulate(gruppe_b, nbins = ziel$G)
  # Panel B bezeichnet das größte Itemprofil als P1, das zweitgrößte als P2 usw.
  gruppe_b <- match(gruppe_b, order(-n_b, seq_along(n_b)))
  anzahl <- table(factor(gruppe_a, levels = seq_len(a$classes)),
                  factor(gruppe_b, levels = seq_len(ziel$G)))

  info_a <- subset(profilwerte, land == studie & panel == "A")
  info_a <- info_a[order(info_a$profil), ]
  info_b <- subset(profilwerte, land == studie & panel == "B")
  info_b <- info_b[order(info_b$profil), ]
  stopifnot(identical(info_a$profil, seq_len(a$classes)),
            identical(info_a$bezeichnung, unname(a$class_labels)),
            identical(info_b$profil, seq_len(ziel$G)),
            all(rowSums(anzahl) == info_a$n), all(colSums(anzahl) == info_b$n),
            sum(anzahl) == length(ids_a), all(info_a$n > 0), all(info_b$n > 0))

  # Beide Prozente beziehen sich auf dieselbe Schnittmenge, mit verschiedenen Nennern.
  out <- as.data.frame(anzahl, responseName = "n", stringsAsFactors = FALSE)
  i <- as.integer(out$Var1)
  j <- as.integer(out$Var2)
  dat <- data.frame(study = studie, main_id = i, main_name = info_a$bezeichnung[i],
                    main_color = info_a$farbe[i], main_n = info_a$n[i],
                    item_id = j, item_n = info_b$n[j], n = out$n,
                    pct_main = 100 * out$n / info_a$n[i], pct_item = 100 * out$n / info_b$n[j])
  dat[order(-dat$main_n, dat$main_id, dat$item_id), ]
}

daten <- do.call(rbind, lapply(c("AUT_2017", "GRC_2019", "DEU_2021"), zuordnungen))
write.csv(daten, file.path(ausgabe, "zuordnungen.csv"), row.names = FALSE, fileEncoding = "UTF-8")

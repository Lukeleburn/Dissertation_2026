# Gleicher Gauß-Mischmodellschätzer, Standardinitialisierung und EM-Einstellungen wie
# tidyLPA in 03_A/B/B1. Die Bootstrap-Standardfehler und Likelihood-Ratio-Tests von
# tidyLPA sind für die hier verglichenen Informationskriterien und Schätzwerte entbehrlich.
suppressPackageStartupMessages(library(mclust))
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
out <- normalizePath(args[2], mustWork = TRUE)
studies <- c("AUT_2017","GRC_2019","DEU_2021")
specs <- c(M1="EEI", M2="VVI", M3="EEE", M6="VVV")
base_seed <- 20262301L
reference_g <- c(AUT_2017=4L,GRC_2019=3L,DEU_2021=3L)
reference_model <- c(AUT_2017="M3",GRC_2019="M2",DEU_2021="M2")
stage <- match.arg(args[1], c("raster","final","stabilitaet"))
workers <- as.integer(Sys.getenv("LPA_WORKERS", "4"))
stopifnot(length(workers) == 1L, !is.na(workers), workers >= 1L)
if (.Platform$OS.type == "windows") workers <- 1L
# Nach der Referenzschätzung ist die macOS-BLAS initialisiert. Weitere Fits
# seriell ausführen, da ein fork die bereits laufenden BLAS-Threads nicht erbt.
if (stage=="stabilitaet" && Sys.info()[["sysname"]]=="Darwin") workers <- 1L

# tidyLPA (Version im Projekt) zählt bei M3 und M6 die beiden symmetrischen
# Positionen einer Kovarianz separat. Für den identischen Vergleich mit Kapitel 8
# wird diese Konvention ausgewiesen. Mclust zählt jede freie Kovarianz einmal.
zusaetzliche_parameter <- function(d,G,modell) {
  d*(d-1)/2 * ifelse(modell=="M3",1,ifelse(modell=="M6",G,0))
}

fit_once <- function(study, G, modell, seed, jitter_sd=0, save_model=FALSE) {
  input <- inputs[[study]]
  X <- input$X
  n <- nrow(X)
  set.seed(seed)
  if (jitter_sd > 0) X <- X + matrix(rnorm(length(X), sd=jitter_sd), nrow=n)
  model <- unname(specs[modell])
  fit <- tryCatch(Mclust(X, G=G, modelNames=model, verbose=FALSE, warn=FALSE),
                  error=function(e) NULL)
  r <- data.frame(study,G,modell,N=n,seed,jitter_sd,AIC=NA_real_,BIC=NA_real_,BIC_mclust=NA_real_,
                  SABIC=NA_real_,Entropie=NA_real_,n_min=NA_integer_,min_eigen=NA_real_,
                  status="keine konvergierte Schätzung", stringsAsFactors=FALSE)
  record <- NULL
  if (!is.null(fit) && isTRUE(all(attr(fit$BIC,"returnCodes")==0L)) &&
      is.finite(fit$loglik) && all(is.finite(fit$z)) && max(abs(rowSums(fit$z)-1)) <= 1e-7) {
    z <- matrix(fit$z,nrow=n)
    counts <- tabulate(max.col(z,ties.method="first"),nbins=G)
    S <- fit$parameters$variance$sigma
    r$min_eigen <- min(vapply(seq_len(dim(S)[3L]),function(j) {
      min(eigen(S[,,j], symmetric=TRUE,only.values=TRUE)$values)
    }, numeric(1)))
    p <- fit$df + zusaetzliche_parameter(ncol(X),G,modell)
    r$BIC_mclust <- -fit$bic
    r$AIC <- -2*fit$loglik+2*p
    r$BIC <- -2*fit$loglik+log(n)*p
    r$SABIC <- -2*fit$loglik+log((n+2)/24)*p
    r$Entropie <- if (G>1) 1+sum(z[z>0]*log(z[z>0]))/(n*log(G)) else NA_real_
    r$n_min <- min(counts)
    r$status <- if (r$min_eigen <= 1e-6) "nahezu singulär" else if (min(counts)<ceiling(.02*n)) "Profil unter zwei Prozent" else "zulässig"
    if (save_model) {
      ord <- order(-counts,seq_along(counts))
      means <- matrix(fit$parameters$mean,nrow=ncol(X))[,ord,drop=FALSE]
      colnames(means) <- paste0("P",seq_len(G))
      rownames(means) <- colnames(X)
      posterior <- z[,ord,drop=FALSE]
      colnames(posterior) <- colnames(means)
      spec <- data.frame(model=model,k=G,bic=r$BIC,aic=r$AIC,sabic=r$SABIC,
                         entropy=r$Entropie,min_modal_share=r$n_min/n,seed=seed)
      record <- list(study=study,respondent_id=input$respondent_id,X=input$X,means=means,
                     posterior=posterior,spec=spec,original_class_order=ord)
    }
  }
  list(row=r,fit=record)
}
# Ausschließlich die bereits auf die Eingabedaten der Hauptanalyse geprüften
# Itemantworten und Fallkennungen übernehmen. Alle Modelle neu initialisieren.
inputs <- setNames(lapply(studies,function(id) {
  input <- readRDS(file.path(out,id,"itemdaten.rds"))[c("X","respondent_id")]
  stopifnot(is.matrix(input$X), nrow(input$X)==length(input$respondent_id),
            !anyDuplicated(input$respondent_id), all(is.finite(input$X)))
  input
}), studies)
run_jobs <- function(jobs,fun) {
  runs <- parallel::mclapply(seq_len(nrow(jobs)), function(i) fun(jobs[i,,drop=FALSE]), mc.cores=workers,mc.set.seed=FALSE)
  stopifnot(all(vapply(runs,is.data.frame,logical(1))))
  do.call(rbind,runs)
}
export_selected <- function(finals) {
  selected <- list()
  for (id in unique(finals$study)) {
    iddir <- file.path(out,id)
    dir.create(iddir,showWarnings=FALSE)
    r <- subset(finals,study==id & status=="zulässig")
    r <- r[order(r$BIC,r$AIC,-r$Entropie),]
    for (role in c("haupt","analog")) {
      choice <- if (role=="haupt") r[1,] else r[r$G==reference_g[id] & r$modell==reference_model[id],]
      if (!nrow(choice)) {
        writeLines("Keine zulässige Lösung im Hauptverfahren für die vorgegebene Profilzahl und Kovarianzstruktur.",
                   file.path(iddir,"gleiche_spezifikation_fehlt.txt"))
        next
      }
      record <- fit_once(id,choice$G,choice$modell,choice$seed,save_model=TRUE)
      stopifnot(abs(record$row$BIC-choice$BIC)<1e-6)
      if (id!="DEU_2021") {
        check <- fit_once(id,choice$G,choice$modell,base_seed+99L,save_model=TRUE)
        stopifnot(abs(check$row$BIC-choice$BIC)<1e-7, identical(check$fit$posterior,record$fit$posterior))
      }
      choice$role <- role
      selected[[paste(id,role)]] <- choice
      filename <- if (role=="haupt") "beste_loesung.rds" else "gleiche_spezifikation.rds"
      saveRDS(record$fit,file.path(iddir,filename))
    }
  }
  do.call(rbind,selected)
}

if (stage == "raster") {
  # Gleiches hierarchisches Startverfahren in jeder Zelle. Für N>2.000 wird
  # mclust-standardmäßig eine Zufallsteilmenge für die INITIALISIERUNG gezogen.
  jobs <- expand.grid(study=studies, G=1:5, modell=names(specs),stringsAsFactors=FALSE)
  grid <- run_jobs(jobs,function(j) fit_once(j$study,j$G,j$modell,base_seed)$row)
  write.csv(grid,file.path(out,"modellraster.csv"),row.names=FALSE)
  print(do.call(rbind,lapply(split(subset(grid,status=="zulässig"),subset(grid,status=="zulässig")$study),
                             function(r) head(r[order(r$BIC),],5))))
}
if (stage == "final") {
  # Bei N über 2.000 variiert die hierarchische Anfangspartition mit dem Seed.
  # Alle Rasterzellen erhalten dieselben 100 deutschen Startpartitionen. So wird
  # auch geprüft, ob ein im ersten Raster schlechteres Modell die anderen überholt.
  # Bei den kleineren Stichproben benutzt die Standardinitialisierung alle Fälle;
  # bei identischen Daten erzeugt sie unabhängig vom Seed dieselbe Lösung.
  de <- "DEU_2021"
  X <- inputs[[de]]$X
  seeds <- data.frame(seed=base_seed+0:99)
  multi <- run_jobs(seeds,function(j) {
    set.seed(j$seed)
    B <- mclustBIC(X,G=1:5,modelNames=unname(specs),verbose=FALSE,warn=FALSE)
    code <- as.vector(attr(B,"returnCodes"))
    rows <- expand.grid(G=1:5,modell=names(specs),stringsAsFactors=FALSE)
    rows$seed <- j$seed
    rows$BIC_mclust <- -as.vector(B)
    rows$BIC <- rows$BIC_mclust + log(nrow(X))*zusaetzliche_parameter(ncol(X),rows$G,rows$modell)
    rows$code <- code
    rows
  })
  write.csv(multi,file.path(out,"deutschland_100_starts.csv"),row.names=FALSE)
  grid <- read.csv(file.path(out,"modellraster.csv"))
  # Für jede Modellfamilie ist der BIC-beste konvergierte Lauf nur dann zulässig,
  # wenn er auch die Kriterien für Besetzung und Regularität der Kovarianzmatrizen erfüllt.
  # Bei Ausschluss wird die Liste in Reihenfolge des BIC weiter geprüft.
  combos <- unique(multi[c("G","modell")])
  checked <- run_jobs(combos,function(j) {
    rows <- subset(multi,G==j$G & modell==j$modell & code==0L & is.finite(BIC))
    rows <- rows[order(rows$BIC,rows$seed),]
    if (nrow(rows)) for (i in seq_len(nrow(rows))) {
      f <- fit_once(de,j$G,j$modell,rows$seed[i])$row
      if (f$status == "zulässig") {
        stopifnot(abs(f$BIC-rows$BIC[i])<1e-5)
        return(f)
      }
    }
    outrow <- grid[grid$study==de & grid$G==j$G & grid$modell==j$modell,]
    stopifnot(outrow$status!="zulässig")
    outrow
  })
  finals <- rbind(grid[grid$study!=de,],checked)
  write.csv(finals,file.path(out,"raster_nach_starts.csv"),row.names=FALSE)
  selected <- export_selected(finals)
  write.csv(selected,file.path(out,"finale_auswahl.csv"),row.names=FALSE)
  print(selected)
}

if (stage == "stabilitaet") {
  # Die im Text verglichene Stabilität der vier deutschen Dreierlösungen.
  id <- "DEU_2021"
  iddir <- file.path(out, id)
  candidates <- c("3/M1", "3/M2", "3/M3", "3/M6")
  grid <- read.csv(file.path(out,"raster_nach_starts.csv"))
  for (candidate in candidates) {
    parts <- strsplit(candidate,"/",fixed=TRUE)[[1]]
    g <- as.integer(parts[1])
    mdl <- parts[2]
    winner <- subset(grid,study==id & G==g & modell==mdl)
    stopifnot(nrow(winner)==1L,winner$status=="zulässig")
    ref <- fit_once(id,g,mdl,winner$seed,save_model=TRUE)$fit
    stopifnot(abs(ref$spec$bic-winner$BIC)<1e-6)
    jobs <- data.frame(seed=base_seed+seq_len(70),sd=rep(c(0,.01),c(20,50)))
    ref_classes <- max.col(ref$posterior,ties.method="first")
    tests <- run_jobs(jobs,function(j) {
      r <- fit_once(id,g,mdl,j$seed,j$sd,save_model=TRUE)
      row <- r$row
      row$ARI <- NA_real_
      if (!is.null(r$fit)) row$ARI <- adjustedRandIndex(ref_classes, max.col(r$fit$posterior,ties.method="first"))
      row
    })
    path <- file.path(iddir,paste0("stabilitaet_G",g,"_",mdl,".csv"))
    write.csv(tests,path,row.names=FALSE)
    print(aggregate(ARI~jitter_sd,tests,function(v) c(n=length(v),mean=mean(v),median=median(v),min=min(v),max=max(v))))
  }
}

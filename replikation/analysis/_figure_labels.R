# Redaktionelle Anzeigenamen für die Endfassung (Word-Lektorat, 20.10.2026).
# Die Regeln wirken ausschließlich auf bereits aufgebaute Text-Grobs.
# Daten, Modellobjekte, Klassen, Farbzuordnungen und Geometrien bleiben erhalten.

diss_label_text <- function(x) {
  if (!is.character(x)) return(x)
  replacements <- c(
    "Einkommensposition" = "Haushaltseinkommen",
    "Relativer Haushaltseinkommensrang" = "Haushaltseinkommen",
    "relativer Haushaltseinkommensrang" = "Haushaltseinkommen",
    "Einkommensrang" = "Haushaltseinkommen",
    "demographisch" = "demografisch", "Demographisch" = "Demografisch",
    "soziodemographisch" = "soziodemografisch", "Soziodemographisch" = "Soziodemografisch",
    "neigende" = "geneigte", "Ziel-Wahljahre" = "Zielwahljahre",
    "Links-Rechts Position" = "Links-Rechts-Position",
    "Links Rechts Position" = "Links-Rechts-Position",
    "Manifesto Sätze" = "Manifesto-Sätze", "Manifestosätze" = "Manifesto-Sätze",
    "Ziel Wahlkontext" = "Zielwahlkontext",
    "anti-elitistisch" = "anti-elitär", "Anti-elitistisch" = "Anti-elitär",
    "Stabilitaet" = "Stabilität", "gegenueber" = "gegenüber",
    "Loesungen" = "Lösungen", "Loesung" = "Lösung",
    "Referenzloesung" = "Referenzlösung", "ueber " = "über "
  )
  for (a in names(replacements)) x <- gsub(a, replacements[[a]], x, fixed = TRUE)
  x <- gsub("[Nn]ahe[[:space:]]+stehende Partei", "Nächststehende Partei", x)
  x <- gsub("\\b(95|50)[[:space:]]*%[- ]Intervall", "\\1-Prozent-Intervall", x, perl=TRUE)
  x <- gsub("\\b(95|50)[[:space:]]*Prozent[[:space:]]*-?[[:space:]]*Intervall",
            "\\1-Prozent-Intervall", x, perl=TRUE)
  x <- gsub("(^|\\n)(Lesehilfe|Hinweis):[[:blank:]]*", "\\1", x, perl=TRUE)
  x <- gsub(" | ", "; ", x, fixed=TRUE)
  x <- gsub(" — ", " – ", x, fixed=TRUE)
  x <- gsub(" - ", " – ", x, fixed=TRUE)
  x <- gsub("(?<=\\d)-(?=\\d)", "–", x, perl=TRUE)
  x <- gsub("Je weiter die Verteilung rechts liegt",
            "Je weiter rechts die Verteilung liegt", x, fixed=TRUE)
  x <- gsub("Einwanderungsskepsis = 10 [−–-] immigration; höhere Werte bedeuten stärkere Skepsis\\.",
            "Einwanderungsskala umgepolt: Höhere Werte bedeuten stärkere Einwanderungsskepsis.", x, perl=TRUE)
  x <- gsub("Einwanderungsskepsis = 10 [−–-] immigration\\.",
            "Einwanderungsskala umgepolt: Höhere Werte bedeuten stärkere Einwanderungsskepsis.", x, perl=TRUE)
  for (word in c("Vertrauens","Misstrauens","Kontroll","Kompromiss","Test","Churchill")) {
    x <- gsub(paste0(word,"[ -]?[Ii]tem"), paste0(word,"-Item"), x, perl=TRUE)
  }
  # Decimal points in fractional numbers; thousands separators are retained.
  x <- gsub("(?<![[:alnum:],.])(-?0)\\.([0-9]+)", "\\1,\\2", x, perl=TRUE)
  standalone <- grepl("^[-−]?[1-9][0-9]*\\.[0-9]{1,2}%?$",x)
  x[standalone] <- sub(".",",",x[standalone],fixed=TRUE)
  x <- gsub("([0-9])%", "\\1 %", x, perl=TRUE)
  x <- gsub("(?<![[:alnum:],.])([1-9][0-9]*)\\.([0-9]{1,2})(?![0-9])",
            "\\1,\\2", x, perl=TRUE)
  x <- gsub("(?<![[:alnum:]])-(?=[0-9])", "−", x, perl=TRUE)
  # Versionsnummern sind keine deutschen Dezimalzahlen.
  x <- gsub("PopuList 4,0", "PopuList 4.0", x, fixed=TRUE)
  x <- gsub("Gestrichelte Linie = Zielwahlkontext",
            "Gestrichelte Linie: Zielwahlkontext", x, fixed=TRUE)
  x <- gsub("Global ausgeschlossen: Erwerbsstatus: arbeitslos.",
            "Nicht im Modell berücksichtigt: Erwerbsstatus „arbeitslos“.", x, fixed=TRUE)
  x <- gsub("Rooduijn u. a. 2026 & Zaslove, Meijers, und Huber 2024",
            "Rooduijn et al. (2026) und Zaslove et al. (2024)", x, fixed=TRUE)
  x <- gsub("CSES5 (2023)", "CSES (2023)", x, fixed=TRUE)
  x <- gsub(" % ;", " %;", x, fixed=TRUE)
  x
}

diss_text_labels <- function(g) {
  out <- if (inherits(g,"text") && is.character(g$label)) g$label else character()
  if (!is.null(g$grobs)) for (v in g$grobs) out <- c(out,diss_text_labels(v))
  if (!is.null(g$children)) for (v in g$children) out <- c(out,diss_text_labels(v))
  out
}

diss_map_text <- function(g, fun) {
  if (inherits(g,"text") && is.character(g$label)) g$label <- fun(g$label)
  if (!is.null(g$grobs)) g$grobs <- lapply(g$grobs,diss_map_text,fun=fun)
  if (!is.null(g$children))
    for (i in seq_along(g$children)) g$children[[i]] <- diss_map_text(g$children[[i]],fun)
  g
}

diss_pp_ticks <- function(labels) {
  vapply(labels, function(s) {
    n <- gsub("[ %]","",s)
    n <- sub("−","-",n,fixed=TRUE)
    n <- sub(",",".",n,fixed=TRUE)
    if (!grepl("^-?[0-9]+(\\.[0-9]+)?$",n)) return(s)
    value <- as.numeric(n) * if (grepl("%",s,fixed=TRUE)) 1 else 100
    format(value,trim=TRUE,scientific=FALSE,decimal.mark=",")
  }, character(1), USE.NAMES=FALSE)
}

diss_units_grob <- function(g) {
  if (inherits(g,"gtable") && !is.null(g$layout)) {
    xi <- which(g$layout$name %in% c("xlab-b","xlab-t"))
    title <- paste(unlist(lapply(g$grobs[xi],diss_text_labels)),collapse=" ")
    if (grepl("(Veränderung|Differenz).*([Pp]rofil|[Pp]artei).*wahrscheinlichkeit",title) &&
        !grepl("Prozentpunkte", title, fixed=TRUE)) {
      for (i in xi) {
        g$grobs[[i]] <- diss_map_text(g$grobs[[i]], function(s) {
          if (grepl("Parteiwahrscheinlichkeit",s))
            "Differenz der Parteiwahrscheinlichkeit (Prozentpunkte)"
          else "Veränderung der Profilwahrscheinlichkeit (Prozentpunkte)"
        })
      }
      ai <- which(grepl("^axis-b|^axis-t",g$layout$name))
      for (i in ai) g$grobs[[i]] <- diss_map_text(g$grobs[[i]],diss_pp_ticks)
    }
  }
  if (!is.null(g$grobs)) g$grobs <- lapply(g$grobs,diss_units_grob)
  if (!is.null(g$children))
    for (i in seq_along(g$children)) g$children[[i]] <- diss_units_grob(g$children[[i]])
  g
}

diss_editorial_grob <- function(plot) {
  g <- if (inherits(plot,"grob")) plot else if (inherits(plot,"patchwork"))
    patchwork::patchworkGrob(plot) else ggplot2::ggplotGrob(plot)
  before <- g
  g <- diss_units_grob(g)
  g <- diss_map_text(g,diss_label_text)
  # Only text is permitted to change. This also protects nested cowplot panels.
  blank <- function(x) rep("",length(x))
  stopifnot(identical(diss_map_text(before,blank),diss_map_text(g,blank)))
  list(grob=g,before=before)
}

diss_editorial_target <- function(filename) {
  inventory <- Sys.getenv("DISS_EDITORIAL_INVENTORY","")
  if (!nzchar(inventory)) return(filename)
  items <- jsonlite::fromJSON(inventory)
  p <- normalizePath(filename,mustWork=FALSE)
  stage <- Sys.getenv("DISS_EDITORIAL_STAGE","")
  if (nzchar(stage)) {
    staged <- file.path(stage,sub("^.*/figures/manuscript/","",items$target))
    if (p %in% staged) return(p)
  }
  match <- which(items$source==p | items$target==p |
                 sub("/outputs/","/figures/manuscript/",p,fixed=TRUE)==items$target)
  if (!length(match)) return(NA_character_)
  target <- items$target[[match[[1]]]]
  if (nzchar(stage)) target <- file.path(stage,sub("^.*/figures/manuscript/","",target))
  target
}

diss_editorial_draw <- function(plot, filename) {
  pair <- diss_editorial_grob(plot)
  audit <- Sys.getenv("DISS_EDITORIAL_AUDIT","")
  if (nzchar(audit)) {
    id <- digest::digest(filename,algo="xxhash64")
    dir.create(audit,recursive=TRUE,showWarnings=FALSE)
    base::saveRDS(pair,file.path(audit,paste0(id,".rds")))
    jsonlite::write_json(list(filename=filename,geometry_unchanged=TRUE,
        before=diss_text_labels(pair$before),after=diss_text_labels(pair$grob)),
        file.path(audit,paste0(id,".json")),auto_unbox=TRUE,pretty=TRUE)
  }
  grid::grid.newpage()
  grid::grid.draw(pair$grob)
}

# Used by existing plot-only scripts that call ggsave() directly.
diss_editorial_ggsave <- function(filename,plot=ggplot2::last_plot(),
    width=NA,height=NA,units="in",dpi=300,bg="white",...) {
  target <- diss_editorial_target(filename)
  if (is.na(target)) return(invisible(filename))
  if (is.null(bg)) bg <- "white"
  dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE)
  ragg::agg_png(target,width=width,height=height,units=units,res=dpi,background=bg)
  tryCatch(diss_editorial_draw(plot,target),finally=grDevices::dev.off())
  invisible(target)
}

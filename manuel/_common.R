# Outils communs du guide : charge le moteur de SimulationLab (dossier parent)
# et met en cache les simulations utilisées dans le texte.
suppressMessages(library(shiny))
options(OutDec = ",")
racine_app <- NA_character_
for (cand in c("..", "../..", ".")) if (file.exists(file.path(cand, "app.R"))) { racine_app <- normalizePath(cand); break }
charger_app <- function() {
  env <- globalenv()
  if (exists("PED", envir = env)) return(invisible(TRUE))
  old <- setwd(racine_app); on.exit(setwd(old))
  src <- readLines("app.R", encoding = "UTF-8")
  k <- grep("^choix_sc <- ", src)
  eval(parse(text = src[1:k], encoding = "UTF-8"), envir = env)
  invisible(TRUE)
}
charger <- function(nom, f) {
  dir.create("_cache", showWarnings = FALSE)
  fic <- file.path("_cache", paste0(nom, ".rds"))
  sig <- unname(tools::md5sum(c(file.path(racine_app, c("app.R", list.files(file.path(racine_app, "R"), full.names = FALSE) |> (\(x) file.path("R", x))())))))
  cle <- paste(c(sig, deparse(f)), collapse = "|")
  if (file.exists(fic)) { x <- readRDS(fic); if (identical(x$cle, cle)) return(x$val) }
  val <- f(); saveRDS(list(cle = cle, val = val), fic); val
}
# Formats français
v  <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
pc <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d, decimal.mark = ","), " %")
ent <- function(x) formatC(x, format = "d", big.mark = " ")

# ---- Métadonnées des expériences --------------------------------------------
charger_app()
NOMS_TOUS <- c(NOMS, NOMS_A, NOMS_B, NOMS_C, NOMS_D, NOMS_E, NOMS_F, NOMS_G, NOMS_H)
Q_I <- list(
  MC01 = "L'inégalité des variances change-t-elle les conclusions ?",
  MC02 = "Les tests t résistent-ils à une distribution asymétrique ?",
  MC03 = "Combien de résultats significatifs peuvent être faux ?",
  MC04 = "Un intervalle de confiance à 95 % couvre-t-il la vraie moyenne 95 % du temps ?",
  MC05 = "Le bootstrap est-il une solution à la non-normalité ?",
  MC06 = "Combien de participants faut-il pour détecter un effet ?",
  MC07 = "Que se passe-t-il si on arrête la collecte dès que p < 0,05 ?",
  MC08 = "Une corrélation indique-t-elle un effet direct ?",
  MC09 = "Une faible fidélité réduit-elle la corrélation observée ?",
  MC10 = "Plus de prédicteurs, est-ce toujours mieux ?")
Q_TOUS <- c(Q_I, lapply(c(QUESTIONS_A, QUESTIONS_B, QUESTIONS_C, QUESTIONS_D, QUESTIONS_E,
                          QUESTIONS_F, QUESTIONS_G, QUESTIONS_H), `[[`, "t"))
SERIES <- list(
  I   = list(titre = "Propriétés des méthodes", ids = names(NOMS)),
  II  = list(titre = "Les données et leurs pièges ; modèles et conclusions", ids = c(names(NOMS_A), names(NOMS_B))),
  III = list(titre = "Modèles à l’épreuve ; décisions et cibles", ids = c(names(NOMS_C), names(NOMS_D))),
  IV  = list(titre = "Psychométrie et analyse multivariée", ids = names(NOMS_E)),
  V   = list(titre = "Plans, synthèses et inférence", ids = names(NOMS_F)),
  VI  = list(titre = "Modèles complexes et généralisation", ids = names(NOMS_G)),
  VII = list(titre = "Pièges avancés", ids = names(NOMS_H)))
tab_serie <- function(serie, caption = NULL) {
  ids <- SERIES[[serie]]$ids
  d <- data.frame(Code = ids, Expérience = unname(NOMS_TOUS[ids]),
                  `Question posée` = vapply(ids, function(i) Q_TOUS[[i]], ""), check.names = FALSE)
  knitr::kable(d, row.names = FALSE, caption = caption)
}
etapes_txt <- function(id) vapply(1:3, function(i) PED[[id]]$etapes[[i]]$titre, "")
# Tableau « méthode × étape » pour un indicateur.
PCT <- c("taux", "couverture", "taux_rejet", "taux_decision", "correct", "sous", "sur", "validite")
tab_etapes <- function(R, id, k, lib, d = 3, methodes = NULL, caption = NULL) {
  r <- R[[id]]; m <- as.character(r[[1]]$table$methode)
  if (!is.null(methodes)) m <- m[methodes]
  f <- function(x) if (!is.finite(x)) "—" else if (k %in% PCT) pc(x) else v(x, d)
  tb <- data.frame(Méthode = m, check.names = FALSE)
  for (i in 1:3) { t <- r[[i]]$table; tb[[paste0(i, ". ", etapes_txt(id)[i])]] <- vapply(m, function(mm) f(t[[k]][match(mm, t$methode)]), "") }
  knitr::kable(tb, row.names = FALSE, caption = caption, align = c("l", rep("r", 3)))
}
val <- function(R, id, i, k, meth = 1) { t <- R[[id]][[i]]$table; if (is.character(meth)) meth <- match(meth, t$methode); t[[k]][meth] }
marge <- function(p, B) 1.96 * sqrt(p * (1 - p) / B)
# Liste commentée des expériences d'une série (sauf l'exemple), tirée de l'application.
autres <- function(serie, sauf = NULL) {
  ids <- setdiff(SERIES[[serie]]$ids, sauf)
  out <- vapply(ids, function(i) {
    g <- PED[[i]]
    et <- paste(vapply(1:3, function(k) g$etapes[[k]]$titre, ""), collapse = " → ")
    paste0("**", i, " — ", NOMS_TOUS[[i]], ".** ", g$objectif, " *Parcours : ", et, ".*")
  }, "")
  cat(paste0("- ", out, collapse = "\n"), "\n")
}

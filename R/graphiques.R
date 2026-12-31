# Graphiques des pourcentages : échelle adaptée et marges d'erreur Monte-Carlo visibles.
pct_lab <- function(x, d = 1) paste0(formatC(x, format = "f", digits = d, decimal.mark = ","), " %")

# Intervalle Monte-Carlo binomial à 95 % (proportions entre 0 et 1).
ic_binom <- function(p, n) {
  n <- rep_len(n, length(p))
  se <- ifelse(is.finite(p) & is.finite(n) & n > 0, sqrt(pmax(p * (1 - p), 0) / n), NA_real_)
  cbind(pmax(0, p - 1.96 * se), pmin(1, p + 1.96 * se))
}

# Points et intervalles pour un seul indicateur en pourcentage (taux de rejet, couverture...).
# v, inf, sup, ref, cible : proportions. L'axe est agrandi lorsque les valeurs sont proches.
graph_taux <- function(v, inf = NULL, sup = NULL, noms, couleurs = "#2878B5", ref = NULL,
                       cible = NULL, ylab = "Pourcentage", nom_cible = "Niveau visé") {
  k <- length(v); couleurs <- rep_len(couleurs, k)
  tout <- 100 * c(v, inf, sup, ref, cible); tout <- tout[is.finite(tout)]
  if (!length(tout)) { plot.new(); text(.5, .5, "Aucun résultat défini"); return(invisible(NULL)) }
  lo <- min(tout); hi <- max(tout)
  ylim <- c(0, 100)
  if (hi - lo < 45) {
    ylim <- c(max(0, floor((lo - 4) / 5) * 5), min(100, ceiling((hi + 4) / 5) * 5))
    if (diff(ylim) < 10) ylim <- if (ylim[1] == 0) c(0, 10) else c(max(0, ylim[2] - 10), ylim[2])
  }
  bornes <- ylim
  if (ylim[2] >= 100) ylim[2] <- 102   # un point à 100 % reste entier
  par(mar = c(3.8, 4.8, 1.6, 1), las = 1, bg = "white", col.axis = "#415454", fg = "#7a8d89", cex.axis = 1)
  plot.new(); plot.window(xlim = c(.5, k + .5), ylim = ylim)
  tic <- pretty(bornes, n = 6); tic <- tic[tic >= bornes[1] & tic <= bornes[2]]
  abline(h = tic, col = "#e4ece9", lwd = 1)
  axis(2, at = tic, labels = pct_lab(tic, if (all(tic == round(tic))) 0 else 1))
  axis(1, at = seq_len(k), labels = noms, tick = FALSE, padj = .5, line = -.4, cex.axis = .95)
  title(ylab = ylab, line = 3.6)
  if (bornes[1] > 0 || bornes[2] < 100)
    mtext("Échelle verticale agrandie", side = 3, adj = 0, line = .3, cex = .78, col = "#6f807c")
  if (!is.null(cible) && is.finite(cible)) {
    abline(h = 100 * cible, lty = 2, col = "#365652", lwd = 1.6)
    mtext(paste0(nom_cible, " : ", pct_lab(100 * cible, if (100 * cible == round(100 * cible)) 0 else 1)),
          side = 3, adj = 1, line = .3, cex = .78, col = "#365652")
  }
  ok <- is.finite(v)
  if (!is.null(inf) && !is.null(sup)) {
    oki <- ok & is.finite(inf) & is.finite(sup) & (sup > inf)
    if (any(oki)) arrows(which(oki), 100 * inf[oki], which(oki), 100 * sup[oki], angle = 90, code = 3,
                         length = .06, lwd = 1.8, col = "#243E3D")
  }
  if (!is.null(ref)) { okr <- is.finite(ref); if (any(okr)) points(which(okr) + .2, 100 * ref[okr], pch = 23, bg = "white", col = "#173e39", cex = 1.5, lwd = 1.5) }
  points(which(ok), 100 * v[ok], pch = 21, bg = couleurs[ok], col = "white", cex = 2.3, lwd = 1.5)
  if (any(ok)) {
    # Étiquette lisible même sur la ligne pointillée : contour blanc.
    dy <- diff(par("usr")[3:4]) * .006; dx <- diff(par("usr")[1:2]) * .003
    for (o in list(c(-1, 0), c(1, 0), c(0, -1), c(0, 1), c(-1, -1), c(1, 1), c(-1, 1), c(1, -1)))
      text(which(ok) - .1 + o[1] * dx, 100 * v[ok] + o[2] * dy, pct_lab(100 * v[ok]), pos = 2, cex = .9, col = "white", font = 2)
    text(which(ok) - .1, 100 * v[ok], pct_lab(100 * v[ok]), pos = 2, cex = .9, col = "#183f39", font = 2)
  }
  if (any(!ok)) text(which(!ok), mean(bornes), "Non défini", cex = .85, col = "#6f807c")
  invisible(NULL)
}

# Barres d'erreur Monte-Carlo (95 %) ajoutées à un barplot groupé en pourcentages.
# b : positions renvoyées par barplot(beside = TRUE) ; v : matrice de proportions ; n : effectifs par colonne.
barres_ic <- function(b, v, n) {
  b <- as.matrix(b); v <- as.matrix(v)
  for (i in seq_len(nrow(v))) {
    ic <- ic_binom(v[i, ], n)
    ok <- is.finite(ic[, 1]) & is.finite(ic[, 2]) & ic[, 2] > ic[, 1]
    if (any(ok)) arrows(b[i, ok], 100 * ic[ok, 1], b[i, ok], 100 * ic[ok, 2], angle = 90, code = 3, length = .035, lwd = 1.3, col = "#243E3D")
  }
}
n_valides <- function(a) { t <- a$table; if ("nb_valides" %in% names(t)) ifelse(is.finite(t$nb_valides) & t$nb_valides > 0, t$nb_valides, a$B) else rep(a$B, nrow(t)) }

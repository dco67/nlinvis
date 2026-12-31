library(shiny)
library(ggplot2)

# -------------------------------------------------------------------------
# Régression non linéaire — 2026
# Daniel Coulombe, Ph.D.
# Géométrie de la somme des carrés des résidus (SCR) pour des modèles à deux
# paramètres : Gauss-Newton, Levenberg-Marquardt, incertitude (ellipse
# linéarisée, région exacte, profils) et diagnostic.
# -------------------------------------------------------------------------

B2_GOMPERTZ <- 8

# ---- Mise en forme ---------------------------------------------------------
fmt <- function(x, d = 2) {
  x <- round(as.numeric(x), d)
  x[!is.na(x) & x == 0] <- 0
  out <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  out[!is.finite(x)] <- "—"
  sub("^-", "−", out)
}
nombre_fr <- fmt
fmj <- function(x, d = 2) {
  out <- fmt(x, d)
  out <- gsub(",", "{,}", out, fixed = TRUE)
  out <- gsub(" ", "\\,", out, fixed = TRUE)
  gsub("−", "-", out, fixed = TRUE)
}
fsci <- function(x, d = 2) {
  if (!is.finite(x)) return("—")
  if (x == 0) return("0")
  if (abs(x) < 1e5 && abs(x) >= 1e-3) return(fmt(x, d))
  e <- floor(log10(abs(x))); paste0(fmt(x / 10^e, d), " × 10^", e)
}

renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote({
    .op <- options(OutDec = ",")
    tryCatch({
      .res <- .(expr)
      if (inherits(.res, "ggplot")) suppressWarnings(print(.res))
      invisible(NULL)
    }, finally = options(.op))
  })
  shiny::renderPlot(expr, ..., env = env, quoted = TRUE)
}

theme_rnl <- function(base = 16) {
  theme_minimal(base_size = base) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          axis.title = element_text(face = "bold"),
          plot.title = element_text(face = "bold", size = base + 1))
}
palette_relief <- c("#1B4F72", "#2E86C1", "#F7DC6F", "#CA6F1E", "#7B241C")

# =========================================================================
# 1. Les quatre modèles (deux paramètres libres chacun)
# =========================================================================

modeles <- list(
  lineaire = list(
    titre = "Régression linéaire", p1 = "Ordonnée à l'origine", p2 = "Pente",
    s1 = "b_0", s2 = "b_1", formule = "y = b_0 + b_1\\, t",
    r1 = c(-30, 90), r2 = c(-6, 12), vue1 = c(0, 50), vue2 = c(-1, 7),
    lineaire = TRUE,
    valide = function(p1, p2) all(is.finite(c(p1, p2))),
    prediction = function(t, p1, p2) p1 + p2 * t,
    jacobienne = function(t, p1, p2) cbind(p1 = rep(1, length(t)), p2 = t),
    donnees = function(mois = 36) {
      set.seed(2035); t <- seq(0, 10, length.out = 30)
      data.frame(t = t, y = 20 + 3 * t + rnorm(length(t), 0, 3))
    },
    departs = list(defaut = c(5, 0), eloigne = c(70, -4), oppose = c(-20, 10)),
    noms_departs = c(defaut = "Défaut", eloigne = "Éloigné", oppose = "Opposé")
  ),
  gompertz = list(
    titre = "Croissance de Gompertz", p1 = "Plafond A", p2 = "Vitesse k",
    s1 = "A", s2 = "k", formule = "y = A\\, \\exp\\!\\left(-8\\, e^{-k t}\\right)",
    r1 = c(1, 180), r2 = c(0.005, 0.60), vue1 = c(35, 115), vue2 = c(0.02, 0.35),
    lineaire = FALSE,
    valide = function(p1, p2) all(is.finite(c(p1, p2))) && p1 > 0 && p2 > 0,
    prediction = function(t, p1, p2) p1 * exp(-B2_GOMPERTZ * exp(-p2 * t)),
    jacobienne = function(t, p1, p2) {
      e <- exp(-B2_GOMPERTZ * exp(-p2 * t))
      cbind(p1 = e, p2 = p1 * e * B2_GOMPERTZ * t * exp(-p2 * t))
    },
    donnees = function(mois = 36) {
      # Une seule série : les ajustements courts en reprennent les premiers mois.
      set.seed(2033)
      t <- 1:36
      mu <- 80 * exp(-B2_GOMPERTZ * exp(-0.15 * t))
      y <- pmin(100, pmax(0, mu + rnorm(length(t), 0, 2.5)))
      d <- data.frame(t = t, y = y)
      d[d$t <= mois, , drop = FALSE]
    },
    departs = list(defaut = c(45, 0.30), proche = c(80, 0.15), difficile = c(140, 0.05)),
    noms_departs = c(defaut = "Défaut", proche = "Près de la vallée", difficile = "Difficile")
  ),
  sinus = list(
    titre = "Signal périodique", p1 = "Amplitude a", p2 = "Pulsation ω",
    s1 = "a", s2 = "\\omega", formule = "y = a \\sin(\\omega t)",
    r1 = c(0, 15), r2 = c(0.10, 2.00), vue1 = c(0, 15), vue2 = c(0.10, 2.00),
    lineaire = FALSE,
    valide = function(p1, p2) all(is.finite(c(p1, p2))),
    prediction = function(t, p1, p2) p1 * sin(p2 * t),
    jacobienne = function(t, p1, p2) cbind(p1 = sin(p2 * t), p2 = p1 * t * cos(p2 * t)),
    donnees = function(mois = 36) {
      set.seed(2037); t <- seq(0, 10, length.out = 60)
      data.frame(t = t, y = 8 * sin(0.75 * t) + rnorm(length(t), 0, 1.0))
    },
    departs = list(bonne = c(4, 0.60), locale = c(4, 1.55), singulier = c(0, 0.75)),
    noms_departs = c(bonne = "Fréquence basse", locale = "Fréquence haute", singulier = "Amplitude nulle")
  ),
  logistique = list(
    titre = "Transition logistique", p1 = "Milieu c", p2 = "Raideur k",
    s1 = "c", s2 = "k", formule = "y = \\frac{100}{1 + e^{-k (t - c)}}",
    r1 = c(-20, 30), r2 = c(0.05, 3), vue1 = c(-3, 27), vue2 = c(0.05, 3),
    lineaire = FALSE,
    valide = function(p1, p2) all(is.finite(c(p1, p2))) && p2 > 0,
    prediction = function(t, p1, p2) 100 * plogis(p2 * (t - p1)),
    jacobienne = function(t, p1, p2) {
      derivee <- 100 * dlogis(p2 * (t - p1))
      cbind(p1 = -p2 * derivee, p2 = (t - p1) * derivee)
    },
    donnees = function(mois = 36) {
      set.seed(2039)
      t <- seq(0, 10, length.out = 40)
      data.frame(t = t, y = 100 * plogis(1.1 * (t - 5.5)) + rnorm(length(t), 0, 2))
    },
    departs = list(defaut = c(4, 0.65), plat = c(26, 2.8)),
    noms_departs = c(defaut = "Dans les données", plat = "Transition tardive et raide")
  )
)

# Domaine de calcul et vue par défaut ; la Gompertz courte demande un domaine plus large.
domaine <- function(nom, mois = 36) {
  m <- modeles[[nom]]
  if (nom == "gompertz" && mois <= 15)
    return(list(r1 = c(1, 350), r2 = c(0.005, 0.50), vue1 = c(5, 350), vue2 = c(0.005, 0.50)))
  list(r1 = m$r1, r2 = m$r2, vue1 = m$vue1, vue2 = m$vue2)
}

scr <- function(d, m, p1, p2) {
  if (!m$valide(p1, p2)) return(Inf)
  aj <- tryCatch(m$prediction(d$t, p1, p2), error = function(e) rep(NaN, nrow(d)))
  if (length(aj) != nrow(d) || any(!is.finite(aj))) return(Inf)
  sum((d$y - aj)^2)
}

grille_scr <- function(d, m, r1, r2, taille = 141) {
  g <- expand.grid(p1 = seq(r1[1], r1[2], length.out = taille), p2 = seq(r2[1], r2[2], length.out = taille))
  g$scr <- mapply(function(a, b) scr(d, m, a, b), g$p1, g$p2)
  g
}

# =========================================================================
# 2. Algorithmes
# =========================================================================

# Gauss-Newton avec recherche linéaire (λ = 1, 1/2, ..., 1/256).
gauss_newton <- function(d, m, p10, p20, maximum = 35, tolerance = 1e-7) {
  theta <- c(as.numeric(p10), as.numeric(p20))
  essais <- list()
  fin <- function(trace, statut, message)
    list(trace = trace, statut = statut, message = message, algo = "gn",
         essais = if (length(essais)) do.call(rbind, essais) else NULL)
  trace <- data.frame(iteration = 0, p1 = theta[1], p2 = theta[2], scr = scr(d, m, theta[1], theta[2]), reglage = NA_real_)
  if (!is.finite(trace$scr[1])) return(fin(trace, "depart_invalide", "Le point de départ ne produit pas de prédictions valides."))
  for (i in seq_len(maximum)) {
    r <- d$y - m$prediction(d$t, theta[1], theta[2])
    j <- m$jacobienne(d$t, theta[1], theta[2])
    if (qr(j)$rank < 2) return(fin(trace, "jacobienne_singuliere", "J'J est singulière : à ce point, les deux paramètres ne sont pas identifiables séparément."))
    pas <- tryCatch(drop(solve(crossprod(j), crossprod(j, r))), error = function(e) NULL)
    if (is.null(pas) || any(!is.finite(pas))) return(fin(trace, "echec_numerique", "Le pas de Gauss-Newton n'a pas pu être calculé."))
    avant <- sum(r^2)
    if (max(abs(pas) / (1 + abs(theta))) < tolerance) return(fin(trace, "convergence", "Le pas de Gauss-Newton est devenu négligeable."))
    lambda <- 1; ok <- FALSE
    while (lambda >= 1 / 256) {
      cand <- theta + lambda * pas
      s <- scr(d, m, cand[1], cand[2])
      ok <- is.finite(s) && s < avant
      essais[[length(essais) + 1L]] <- data.frame(iteration = i, avant = avant, reglage = lambda, p1 = cand[1], p2 = cand[2], scr = s, accepte = ok)
      if (ok) break
      lambda <- lambda / 2
    }
    if (!ok) return(fin(trace, "pas_refuse", "Aucun pas, même avec λ = 1/256, ne diminue la SCR."))
    theta <- cand
    trace <- rbind(trace, data.frame(iteration = i, p1 = theta[1], p2 = theta[2], scr = s, reglage = lambda))
    if (max(abs(lambda * pas) / (1 + abs(theta))) < tolerance && abs(avant - s) / (1 + avant) < sqrt(tolerance))
      return(fin(trace, "convergence", "Les paramètres et la SCR ne changent plus de façon appréciable."))
  }
  fin(trace, "iterations_max", paste0("Arrêt après ", maximum, " itérations sans convergence déclarée."))
}

# Levenberg-Marquardt : (J'J + μ diag(J'J)) δ = J'r ; μ diminue après un succès, augmente après un échec.
levenberg_marquardt <- function(d, m, p10, p20, maximum = 60, tolerance = 1e-7) {
  theta <- c(as.numeric(p10), as.numeric(p20)); mu <- 0.01
  essais <- list()
  fin <- function(trace, statut, message)
    list(trace = trace, statut = statut, message = message, algo = "lm",
         essais = if (length(essais)) do.call(rbind, essais) else NULL)
  trace <- data.frame(iteration = 0, p1 = theta[1], p2 = theta[2], scr = scr(d, m, theta[1], theta[2]), reglage = NA_real_)
  if (!is.finite(trace$scr[1])) return(fin(trace, "depart_invalide", "Le point de départ ne produit pas de prédictions valides."))
  for (i in seq_len(maximum)) {
    r <- d$y - m$prediction(d$t, theta[1], theta[2])
    j <- m$jacobienne(d$t, theta[1], theta[2])
    jtj <- crossprod(j); jtr <- crossprod(j, r); avant <- sum(r^2)
    dg <- pmax(diag(jtj), 1e-10)
    norme <- sqrt(colSums(j^2))
    sensibilite <- norme * (1 + abs(theta)) / max(1, sqrt(sum(d$y^2)))
    rang <- qr(j)$rank
    gradient_relatif <- max(abs(drop(jtr)) / pmax(norme, .Machine$double.xmin)) /
      max(1, sqrt(avant))
    stationnaire <- rang == 2L && min(sensibilite) > 1e-8 && gradient_relatif <= tolerance
    if (stationnaire)
      return(fin(trace, "convergence", "Point stationnaire : le gradient normalisé est négligeable."))
    ok <- FALSE
    for (essai in 1:12) {
      pas <- tryCatch(drop(solve(jtj + mu * diag(dg), jtr)), error = function(e) NULL)
      if (is.null(pas) || any(!is.finite(pas))) { mu <- mu * 10; next }
      cand <- theta + pas
      s <- scr(d, m, cand[1], cand[2])
      ok <- is.finite(s) && s < avant
      essais[[length(essais) + 1L]] <- data.frame(iteration = i, avant = avant, reglage = mu, p1 = cand[1], p2 = cand[2], scr = s, accepte = ok)
      if (ok) break
      mu <- mu * 10
    }
    if (!ok) {
      if (max(sensibilite) <= 1e-8)
        return(fin(trace, "plateau", "Les prédictions sont presque insensibles aux deux paramètres dans ce voisinage. Aucun pas n’a été accepté."))
      if (rang < 2L)
        return(fin(trace, "jacobienne_singuliere", "La jacobienne perd un rang et l’amortissement n’a pas permis de trouver un pas qui réduit la SCR."))
      return(fin(trace, "pas_refuse", "Même fortement amorti, aucun pas ne diminue la SCR."))
    }
    theta <- cand
    trace <- rbind(trace, data.frame(iteration = i, p1 = theta[1], p2 = theta[2], scr = s, reglage = mu))
    mu <- max(mu / 10, 1e-10)
    if (max(abs(pas) / (1 + abs(theta))) < tolerance && abs(avant - s) / (1 + avant) < sqrt(tolerance))
      return(fin(trace, "convergence", "Les paramètres et la SCR ne changent plus de façon appréciable."))
  }
  fin(trace, "iterations_max", paste0("Arrêt après ", maximum, " itérations sans convergence déclarée."))
}

ajuster <- function(d, m, p10, p20, algo = "gn")
  if (algo == "lm") levenberg_marquardt(d, m, p10, p20) else gauss_newton(d, m, p10, p20)

statut_fr <- c(convergence = "Convergence déclarée", jacobienne_singuliere = "Arrêt : jacobienne singulière",
               pas_refuse = "Arrêt : aucun pas accepté", depart_invalide = "Arrêt : départ invalide",
               echec_numerique = "Arrêt numérique", iterations_max = "Arrêt : maximum d'itérations",
               plateau = "Arrêt : plateau (faible sensibilité)")

# SCR que Gauss-Newton « croit voir » au point θk : ||r − J (θ − θk)||².
scr_lineaire <- function(d, m, theta_k, p1, p2) {
  r <- d$y - m$prediction(d$t, theta_k[1], theta_k[2])
  j <- m$jacobienne(d$t, theta_k[1], theta_k[2])
  sum((r - j[, 1] * (p1 - theta_k[1]) - j[, 2] * (p2 - theta_k[2]))^2)
}

# =========================================================================
# 3. Départs raisonnables
# =========================================================================

depart_suggere <- function(nom, d) {
  m <- modeles[[nom]]
  if (nom == "lineaire") {
    b <- coef(lm(y ~ t, d))
    return(list(v = unname(b), texte = "Le modèle est linéaire dans ses paramètres : la régression ordinaire donne directement la solution."))
  }
  if (nom == "logistique") {
    s <- d[d$y > 5 & d$y < 95, ]
    b <- coef(lm(qlogis(y / 100) ~ t, s))
    k <- unname(b[2]); c0 <- unname(-b[1] / b[2])
    return(list(v = c(c0, k), texte = paste0("Linéarisation : pour les ", nrow(s), " observations entre 5 et 95, logit(y/100) = k t − k c est une droite. Sa pente donne k et son intercept donne c.")))
  }
  if (nom == "sinus") {
    om <- seq(0.10, 2.00, by = 0.005)
    best <- sapply(om, function(w) { s <- sin(w * d$t); a <- sum(s * d$y) / sum(s^2); sum((d$y - a * s)^2) })
    w <- om[which.min(best)]; s <- sin(w * d$t); a <- sum(s * d$y) / sum(s^2)
    return(list(v = c(a, w), texte = "Pour chaque pulsation ω d'une grille, l'amplitude optimale se calcule directement (le modèle est linéaire en a) ; on garde la pulsation dont la SCR est la plus faible."))
  }
  # Gompertz : pour chaque plafond A, log(−log(y/A)) = log 8 − k t est une droite en t.
  As <- seq(max(d$y) * 1.05, 350, length.out = 300)
  ev <- sapply(As, function(A) {
    z <- log(-log(pmin(pmax(d$y / A, 1e-3), 0.999)))
    k <- -coef(lm(z ~ d$t))[2]
    if (!is.finite(k) || k <= 0) return(c(Inf, NA))
    c(scr(d, m, A, k), k)
  })
  i <- which.min(ev[1, ])
  list(v = c(As[i], ev[2, i]), texte = "Pour chaque plafond A d'une grille, log(−log(y/A)) = log 8 − k t est une droite dont la pente donne k ; on garde le plafond qui donne la plus petite SCR.")
}

# =========================================================================
# 4. Incertitude
# =========================================================================

inference <- function(d, m, theta, conf = 0.95) {
  n <- nrow(d); p <- 2
  r <- d$y - m$prediction(d$t, theta[1], theta[2])
  j <- m$jacobienne(d$t, theta[1], theta[2])
  jtj <- crossprod(j)
  s2 <- sum(r^2) / (n - p)
  V <- tryCatch(s2 * chol2inv(chol(jtj)), error = function(e) matrix(NA_real_, 2, 2))
  if (qr(j)$rank < p || any(!is.finite(V)) || any(diag(V) <= 0)) return(NULL)
  se <- sqrt(diag(V))
  tq <- qt(1 - (1 - conf) / 2, n - p)
  list(n = n, p = p, scr = sum(r^2), s = sqrt(s2), V = V, se = se,
       corr = V[1, 2] / sqrt(V[1, 1] * V[2, 2]),
       kappa = tryCatch(kappa(cov2cor(V), exact = TRUE), error = function(e) Inf),
       wald = cbind(theta - tq * se, theta + tq * se),
       seuil2 = sum(r^2) * (1 + p / (n - p) * qf(conf, p, n - p)),
       seuil1 = sum(r^2) * (1 + qf(conf, 1, n - p) / (n - p)),
       Fq = qf(conf, p, n - p), tq = tq)
}

ellipse_wald <- function(theta, V, Fq, p = 2, k = 200) {
  e <- eigen(V, symmetric = TRUE)
  a <- seq(0, 2 * pi, length.out = k)
  u <- rbind(cos(a), sin(a))
  pts <- t(theta + e$vectors %*% diag(sqrt(pmax(e$values, 0) * p * Fq)) %*% u)
  data.frame(p1 = pts[, 1], p2 = pts[, 2])
}

# La grille de recherche est indépendante de la fenêtre du graphique.
domaine_profil <- function(nom, mois, theta) {
  p <- domaine(nom, mois)
  if (nom == "gompertz") {
    p$r1 <- c(min(p$r1[1], theta[1] / 2), max(p$r1[2], 3500, 2 * theta[1]))
    p$r2 <- c(min(p$r2[1], theta[2] / 2), max(p$r2[2], 1, 2 * theta[2]))
  } else {
    p$r1 <- range(p$r1, theta[1])
    p$r2 <- range(p$r2, theta[2])
  }
  p
}

grille_profil <- function(bornes, taille, logarithmique = FALSE) {
  if (logarithmique) exp(seq(log(bornes[1]), log(bornes[2]), length.out = taille))
  else seq(bornes[1], bornes[2], length.out = taille)
}

# Pour chaque valeur, le second paramètre est réoptimisé. On affine chaque
# minimum repéré sur la grille, y compris au voisinage des bornes.
profil <- function(d, m, theta, j, valeurs, r_autre, log_autre = FALSE) {
  autre <- 3 - j
  g <- grille_profil(r_autre, 321, log_autre)
  f <- function(v, w) if (j == 1) scr(d, m, v, w) else scr(d, m, w, v)
  prof <- vapply(valeurs, function(v) {
    s <- vapply(g, function(w) f(v, w), numeric(1))
    if (!any(is.finite(s))) return(Inf)
    creux <- which(is.finite(s) & s <= c(Inf, head(s, -1)) &
                     s <= c(tail(s, -1), Inf) &
                     (s < c(Inf, head(s, -1)) | s < c(tail(s, -1), Inf)))
    raffine <- vapply(creux, function(i) {
      limite <- g[c(max(1L, i - 1L), min(length(g), i + 1L))]
      tryCatch(optimize(function(w) f(v, w), limite, tol = 1e-8)$objective,
               error = function(e) s[i])
    }, numeric(1))
    min(s, raffine, f(v, theta[autre]))
  }, numeric(1))
  coupe <- vapply(valeurs, function(v) f(v, theta[autre]), numeric(1))
  data.frame(valeur = valeurs, profil = prof, coupe = coupe)
}

# Toutes les composantes visibles sous le seuil, avec interpolation entre
# deux valeurs de la grille. Un bord atteint reste une borne à déterminer.
ic_profil <- function(pr, seuil) {
  ok <- is.finite(pr$profil) & pr$profil <= seuil
  debut <- which(ok & !c(FALSE, head(ok, -1)))
  fin <- which(ok & !c(tail(ok, -1), FALSE))
  croisement <- function(i, j) {
    x <- pr$valeur[c(i, j)]
    y <- pr$profil[c(i, j)]
    if (any(!is.finite(y)) || diff(y) == 0) return(x[1])
    x[1] + diff(x) * (seuil - y[1]) / diff(y)
  }
  data.frame(
    bas = vapply(debut, function(i) if (i == 1L) pr$valeur[i] else croisement(i, i - 1L), numeric(1)),
    haut = vapply(fin, function(i) if (i == nrow(pr)) pr$valeur[i] else croisement(i, i + 1L), numeric(1)),
    bord_bas = debut == 1L, bord_haut = fin == nrow(pr))
}

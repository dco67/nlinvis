# Depuis la racine du projet : Rscript outils/generer.R
source("outils/moteur.R", encoding = "UTF-8")
options(OutDec = ",")
dir.create("figures", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 13) +
            theme(panel.grid.minor = element_blank(), legend.position = "bottom",
                  plot.title.position = "plot"))
bleu <- "#205A73"; rouge <- "#A04128"; violet <- "#684582"
sauver <- function(nom, g, hauteur = 3.6) {
  ggsave(paste0("figures/", nom, ".png"), g, width = 7.2, height = hauteur,
         dpi = 240, bg = "white", type = "cairo")
}
arrivee <- function(nom, mois, dep, alg = "gn") {
  m <- modeles[[nom]]
  a <- ajuster(m$donnees(mois), m, m$departs[[dep]][1], m$departs[[dep]][2], alg)
  cbind(tail(a$trace, 1), statut = a$statut)
}

ex <- data.frame(t = 0:2, y = c(1, 2, 4))
ex$pred <- 1 + ex$t
sauver("residus", ggplot(ex, aes(t, y)) +
         geom_abline(intercept = 1, slope = 1, colour = bleu, linewidth = 1) +
         geom_segment(aes(xend = t, yend = pred), colour = rouge, linewidth = 1.1) +
         geom_point(size = 2.8) + annotate("text", x = 1.88, y = 3.53, label = "résidu = 1", hjust = 1, colour = rouge) +
         scale_x_continuous(breaks = 0:2, limits = c(-.15, 2.18)) +
         labs(x = "Temps", y = "Réponse"))

m <- modeles$lineaire; d <- m$donnees()
g <- grille_scr(d, m, c(-20, 70), c(-4, 10), 121)
t <- do.call(rbind, lapply(m$departs, function(b) gauss_newton(d, m, b[1], b[2])$trace))
t$trajet <- rep(seq_along(m$departs), each = 2L)
sauver("bol", ggplot(g, aes(p1, p2)) +
         geom_contour(aes(z = log10(scr)), bins = 15, colour = bleu) +
         geom_path(data = t, aes(group = trajet), colour = rouge,
                   arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed")) +
         geom_point(data = t[t$iteration == 0L, ], shape = 21, fill = "white", size = 3) +
         geom_point(data = t[t$iteration == 1L, ], colour = rouge, size = 3) +
         labs(x = "Ordonnée à l’origine", y = "Pente"))

m <- modeles$gompertz; d <- m$donnees(36)
h <- c(.15, .20)
cal <- d[d$t <= 10, ]
A <- vapply(h, function(k) { u <- m$prediction(cal$t, 1, k); sum(u * cal$y) / sum(u^2) }, numeric(1))
cv <- do.call(rbind, lapply(seq_along(h), function(i) {
  tt <- seq(1, 36, by = .1)
  data.frame(t = tt, y = m$prediction(tt, A[i], h[i]),
             modele = paste0("k = ", fmt(h[i]), " ; A = ", fmt(A[i], 1)),
             periode = ifelse(tt <= 10, "Observée", "Extrapolée"))
}))
d$usage <- ifelse(d$t <= 10, "Ajustement", "Réserve")
sauver("gompertz", ggplot(d, aes(t, y)) +
         geom_vline(xintercept = 10, linetype = "dotted", colour = "grey45") +
         geom_line(data = cv, aes(colour = modele, linetype = periode), linewidth = 1) +
         geom_point(aes(shape = usage), size = 2.3) + scale_shape_manual(values = c(16, 1), name = NULL) +
         scale_colour_manual(values = c(bleu, violet), name = NULL) +
         scale_linetype_manual(values = c("Observée" = "solid", "Extrapolée" = "dashed"), guide = "none") +
         labs(x = "Mois", y = "Réponse"))
b <- arrivee("gompertz", 10, "defaut"); theta <- c(b$p1, b$p2)
i <- inference(cal, m, theta)
p <- domaine_profil("gompertz", 10, theta)
z <- sort(unique(c(grille_profil(p$r1, 321, TRUE),
                   seq(max(p$r1[1], theta[1] - 4.5 * i$se[1]), theta[1] + 4.5 * i$se[1], length.out = 101), theta[1])))
pr <- profil(cal, m, theta, 1, z, p$r2, TRUE)
ic <- ic_profil(pr, i$seuil1)
sauver("profil", ggplot(pr, aes(valeur, profil)) +
         geom_rect(data = ic, aes(xmin = bas, xmax = haut, ymin = -Inf, ymax = Inf),
                   inherit.aes = FALSE, fill = "#D9E8F0") +
         geom_line(colour = bleu, linewidth = 1) +
         geom_hline(yintercept = i$seuil1, linetype = "dashed", colour = rouge) +
         scale_x_log10(breaks = c(1, 5, 10, 50, 100, 500, 1000, 3500)) +
         coord_cartesian(ylim = c(6.2, 14)) +
         labs(x = "Plafond A (échelle logarithmique)", y = "SCR profilée"))
print(ic)
print(data.frame(A, k = h,
                 SCR = mapply(function(a, k) scr(cal, m, a, k), A, h),
                 prevision36 = m$prediction(36, A, h)))

m <- modeles$sinus; d <- m$donnees()
tt <- seq(0, 10, length.out = 400)
cv <- do.call(rbind, lapply(c("bonne", "locale"), function(dep) {
  b <- arrivee("sinus", 36, dep)
  data.frame(t = tt, y = m$prediction(tt, b$p1, b$p2),
             depart = unname(m$noms_departs[dep]), scr = b$scr)
}))
sauver("sinus", ggplot(d, aes(t, y)) +
         geom_line(data = cv, aes(colour = depart), linewidth = 1) +
         geom_point(alpha = .6, size = 1.8) +
         scale_colour_manual(values = c(bleu, rouge), name = "Départ") +
         labs(x = "Temps", y = "Réponse"))

m <- modeles$logistique; d <- m$donnees()
cv <- do.call(rbind, lapply(c("defaut", "plat"), function(dep) {
  c <- seq(-3, 27, length.out = 250); k <- m$departs[[dep]][2]
  data.frame(c = c, SCR = vapply(c, function(x) scr(d, m, x, k), numeric(1)),
             k = paste0("k fixé à ", fmt(k)))
}))
sauver("plateau", ggplot(cv, aes(c, SCR, colour = k)) + geom_line(linewidth = 1) +
         scale_colour_manual(values = c(bleu, violet), name = NULL) +
         labs(x = "Milieu c", y = "SCR"))

lignes <- do.call(rbind, lapply(names(modeles), function(nom) {
  do.call(rbind, lapply(if (nom == "gompertz") c(10, 36) else 36, function(mois)
    do.call(rbind, lapply(names(modeles[[nom]]$departs), function(dep)
      do.call(rbind, lapply(c("gn", "lm"), function(alg)
        cbind(modele = nom, mois, depart = dep, algo = alg, arrivee(nom, mois, dep, alg))))))))
}))
print(lignes[, setdiff(names(lignes), "reglage")], row.names = FALSE)

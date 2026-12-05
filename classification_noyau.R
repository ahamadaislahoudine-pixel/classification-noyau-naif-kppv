################################################################################
# Classification par noyau naïf (Nadaraya-Watson, noyau rectangulaire) et k-PPV
#
# Auteur : Islahoudine Ahamada
# Projet d'apprentissage supervisé - M1 Mathématiques Ingénierie
# Université Côte d'Azur
#
# Notations :
#   Sn      = échantillon complet {(Xi, Yi)}, la classe Y est en dernière colonne
#   Am, Te  = sous-échantillons d'apprentissage et de test
#   g_n     = classifieur à noyau naïf (vote majoritaire dans la boule B(x, h))
#   g_kppv  = classifieur des k plus proches voisins
#
# Utilisation : lancer le script depuis le dossier du projet.
#   Parties 1 à 4 : données simulées (aucun fichier nécessaire).
#   Partie 5      : données réelles, si les fichiers DataIM et DataIMTest
#                   (fournis par l'enseignant, non publiés) sont dans data/.
################################################################################

set.seed(123)
dir.create("figures", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)
PAL <- c("firebrick", "steelblue", "darkgreen")

sauver_png <- function(nom, code, largeur = 1000, hauteur = 700) {
  png(file.path("figures", nom), width = largeur, height = hauteur, res = 120)
  on.exit(dev.off())
  code
}

# ---- 1. Classifieurs ------------------------------------------------------------

# Distances euclidiennes ||Xi - x|| pour tous les points de Sn
distances <- function(x, Sn) {
  X <- as.matrix(Sn[, -ncol(Sn)])
  sqrt(colSums((t(X) - as.numeric(x))^2))
}

# Noyau naïf : K(u) = 1{||u|| <= 1}
# Si la boule B(x, h) est vide, on prend le plus proche voisin
g_n <- function(x, Sn, h) {
  Y <- Sn[, ncol(Sn)]
  d <- distances(x, Sn)
  poids <- as.numeric(d <= h)
  if (sum(poids) == 0) return(Y[which.min(d)])
  classes <- sort(unique(Y))
  classes[which.max(sapply(classes, function(c) sum(poids[Y == c])))]
}

# k plus proches voisins
g_kppv <- function(x, Sn, k) {
  Y <- Sn[, ncol(Sn)]
  voisins <- order(distances(x, Sn))[1:k]
  classes <- sort(unique(Y))
  classes[which.max(sapply(classes, function(c) sum(Y[voisins] == c)))]
}

# Risque empirique sur Te d'un classifieur appris sur Am
risque <- function(Te, Am, classifieur, ...) {
  pred <- apply(Te[, -ncol(Te)], 1, classifieur, Sn = Am, ...)
  mean(pred != Te[, ncol(Te)])
}

# ---- 2. Choix du paramètre : Hold-out et V-Fold ---------------------------------

appel <- function(classifieur, nom, p, Te, Am) {
  do.call(risque, c(list(Te = Te, Am = Am, classifieur = classifieur),
                    setNames(list(p), nom)))
}

holdout <- function(Sn, grille, classifieur, nom, p_app = 0.7) {
  idx <- sample(nrow(Sn))
  m <- round(p_app * nrow(Sn))
  sapply(grille, appel, classifieur = classifieur, nom = nom,
         Te = Sn[idx[-(1:m)], ], Am = Sn[idx[1:m], ])
}

vfold <- function(Sn, grille, classifieur, nom, v = 5) {
  Sn <- Sn[sample(nrow(Sn)), ]
  plis <- cut(seq_len(nrow(Sn)), v, labels = FALSE)
  sapply(grille, function(p) mean(sapply(1:v, function(j)
    appel(classifieur, nom, p, Te = Sn[plis == j, ], Am = Sn[plis != j, ]))))
}

# Plusieurs paramètres peuvent atteindre l'erreur minimale (plateau) :
# on prend le paramètre médian du plateau, plus robuste qu'une extrémité.
meilleur <- function(grille, erreurs) {
  ok <- grille[erreurs <= min(erreurs) + 1e-12]
  ok[ceiling(length(ok) / 2)]
}

tracer_erreur <- function(grille, erreurs, nom, titre, couleur) {
  p <- meilleur(grille, erreurs)
  plot(grille, erreurs, type = "b", pch = 16, col = couleur,
       xlab = nom, ylab = "Erreur estimée", main = paste0(titre, " : ", nom, "* = ", p))
  abline(v = p, col = "red", lty = 2, lwd = 2)
}

tracer_frontiere <- function(Sn, classifieur, p, nom = "h", resolution = 60) {
  x1 <- seq(min(Sn[, 1]) - .3, max(Sn[, 1]) + .3, length.out = resolution)
  x2 <- seq(min(Sn[, 2]) - .3, max(Sn[, 2]) + .3, length.out = resolution)
  G <- expand.grid(x1, x2)
  Z <- matrix(apply(G, 1, function(x)
    do.call(classifieur, c(list(x = x, Sn = Sn), setNames(list(p), nom)))), resolution)
  ncl <- length(unique(Sn[, ncol(Sn)]))
  fonds <- c(rgb(1, .7, .7, .5), rgb(.7, .85, 1, .5), rgb(.7, 1, .7, .5))
  image(x1, x2, Z, col = fonds[1:ncl], breaks = (0:ncl) + .5,
        xlab = "X1", ylab = "X2", main = paste(nom, "=", p))
  points(Sn[, 1], Sn[, 2], col = PAL[Sn[, ncol(Sn)]], pch = 19, cex = 0.6)
}

# ---- 3. Données simulées ----------------------------------------------------------

simul_gaussiens <- function(n = 100, sd = 0.4) {
  centres <- list(c(-1, 0), c(1, 0), c(0, 1.5))
  X <- do.call(rbind, lapply(centres, function(m) cbind(rnorm(n, m[1], sd), rnorm(n, m[2], sd))))
  data.frame(X1 = X[, 1], X2 = X[, 2], Y = rep(1:3, each = n))
}

simul_two_moons <- function(n = 200, bruit = 0.1) {
  n2 <- n / 2
  t1 <- runif(n2, 0, pi)
  t2 <- runif(n2, 0, pi)
  X <- rbind(cbind(cos(t1), sin(t1)), cbind(1 - cos(t2), 0.5 - sin(t2))) +
    matrix(rnorm(2 * n, 0, bruit), ncol = 2)
  data.frame(X1 = X[, 1], X2 = X[, 2], Y = rep(1:2, each = n2))
}

Sn_gauss <- simul_gaussiens()
Sn_moons <- simul_two_moons()

sauver_png("01_donnees_simulees.png", {
  par(mfrow = c(1, 2))
  plot(Sn_gauss$X1, Sn_gauss$X2, col = PAL[Sn_gauss$Y], pch = 19, cex = .7,
       xlab = "X1", ylab = "X2", main = "Trois nuages gaussiens", asp = 1)
  plot(Sn_moons$X1, Sn_moons$X2, col = PAL[Sn_moons$Y], pch = 19, cex = .7,
       xlab = "X1", ylab = "X2", main = "Two Moons", asp = 1)
}, largeur = 1400, hauteur = 650)

# Influence de h : sur-apprentissage / bon compromis / sous-apprentissage
sauver_png("02_influence_h.png", {
  par(mfrow = c(1, 3))
  for (h in c(0.05, 0.3, 1.5)) tracer_frontiere(Sn_moons, g_n, h)
}, largeur = 1500, hauteur = 550)

# ---- 4. Calibration et comparaison sur les Two Moons ------------------------------

grille_h <- seq(0.1, 2, by = 0.1)
grille_k <- 1:20
err_ho  <- holdout(Sn_moons, grille_h, g_n, "h")
err_vf  <- vfold(Sn_moons, grille_h, g_n, "h")
err_knn <- vfold(Sn_moons, grille_k, g_kppv, "k")
h_moons <- meilleur(grille_h, err_vf)
k_moons <- meilleur(grille_k, err_knn)

sauver_png("03_calibration_moons.png", {
  par(mfrow = c(1, 3))
  tracer_erreur(grille_h, err_ho, "h", "Hold-out (noyau)", "darkgreen")
  tracer_erreur(grille_h, err_vf, "h", "V-Fold (noyau)", "steelblue")
  tracer_erreur(grille_k, err_knn, "k", "V-Fold (k-PPV)", "darkorange")
}, largeur = 1500, hauteur = 500)

sauver_png("04_frontieres_noyau_kppv.png", {
  par(mfrow = c(1, 2))
  tracer_frontiere(Sn_moons, g_n, h_moons, "h")
  tracer_frontiere(Sn_moons, g_kppv, k_moons, "k")
}, largeur = 1200, hauteur = 600)

# Erreur finale sur un nouveau jeu de test indépendant
Te_moons <- simul_two_moons(1000)
resultats <- data.frame(
  donnees = "Two Moons",
  classifieur = c("Noyau naïf", "k-PPV"),
  parametre = c(paste("h =", h_moons), paste("k =", k_moons)),
  erreur_test = c(risque(Te_moons, Sn_moons, g_n, h = h_moons),
                  risque(Te_moons, Sn_moons, g_kppv, k = k_moons))
)

# ---- 5. Données réelles DataIM (courbes discrétisées en 20 points) ----------------

charger <- function(chemin) { e <- new.env(); get(load(chemin, envir = e)[1], envir = e) }

if (file.exists("data/DataIM")) {
  brut <- charger("data/DataIM")
  Sn_IM <- data.frame(brut[, -1], Y = brut[, 1])        # classe en dernière colonne

  sauver_png("05_courbes_dataim.png", {
    matplot(t(Sn_IM[, -ncol(Sn_IM)]), type = "l", lty = 1, col = PAL[Sn_IM$Y],
            xlab = "Indice j (1 à 20)", ylab = "Valeur de la courbe", main = "Courbes de DataIM")
    legend("topleft", paste("Classe", 1:3), col = PAL, lwd = 2, bg = "white")
  })

  # Nombre moyen de voisins dans la boule B(x, h) : pour h trop petit, la boule
  # est vide et le noyau naïf se ramène au plus proche voisin
  D <- as.matrix(dist(Sn_IM[, -ncol(Sn_IM)])); diag(D) <- Inf
  grille_h_IM <- seq(0.3, 1.5, by = 0.1)
  voisins <- sapply(grille_h_IM, function(h) mean(rowSums(D <= h)))

  # V-Fold répétée 10 fois pour stabiliser l'estimation de l'erreur
  vfold_repete <- function(grille, classifieur, nom, r = 10)
    rowMeans(sapply(1:r, function(i) vfold(Sn_IM, grille, classifieur, nom)))
  grille_k_IM <- c(1, 3, 5, 7, 9, 11, 15)
  err_IM  <- vfold_repete(grille_h_IM, g_n, "h")
  err_kIM <- vfold_repete(grille_k_IM, g_kppv, "k")
  h_IM <- meilleur(grille_h_IM, err_IM)
  k_IM <- meilleur(grille_k_IM, err_kIM)

  sauver_png("06_calibration_dataim.png", {
    par(mfrow = c(1, 3))
    tracer_erreur(grille_h_IM, err_IM, "h", "V-Fold répétée (noyau)", "steelblue")
    tracer_erreur(grille_k_IM, err_kIM, "k", "V-Fold répétée (k-PPV)", "darkorange")
    plot(grille_h_IM, voisins, type = "b", pch = 16, log = "y",
         xlab = "h", ylab = "Voisins moyens dans B(x, h)", main = "Taille de la boule")
    abline(h = 1, lty = 2)
  }, largeur = 1500, hauteur = 500)

  resultats <- rbind(resultats, data.frame(
    donnees = "DataIM (V-Fold répétée)",
    classifieur = c("Noyau naïf", "k-PPV"),
    parametre = c(paste("h =", h_IM), paste("k =", k_IM)),
    erreur_test = c(min(err_IM), min(err_kIM))
  ))

  # Prédiction des 100 courbes du jeu test (sans étiquettes)
  if (file.exists("data/DataIMTest")) {
    X_test <- charger("data/DataIMTest")
    pred <- apply(X_test, 1, g_n, Sn = Sn_IM, h = h_IM)
    write.csv(data.frame(label_predit = pred), "resultats/labels_predits.csv", row.names = FALSE)
    print(table(pred))
  }
}

resultats$erreur_test <- round(resultats$erreur_test, 4)
print(resultats, row.names = FALSE)
write.csv(resultats, "resultats/synthese.csv", row.names = FALSE)

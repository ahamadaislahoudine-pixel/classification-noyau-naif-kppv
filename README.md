# Classification par noyau naïf et k plus proches voisins 🎯

Implémentation **en R, sans bibliothèque de machine learning**, de deux classifieurs non paramétriques :
- le **noyau naïf** (estimateur de Nadaraya-Watson à noyau rectangulaire) : vote majoritaire des points situés dans une boule de rayon *h* ;
- les **k plus proches voisins** (k-PPV).

Les paramètres *h* et *k* sont choisis par **Hold-out** et **validation croisée V-Fold**. Les méthodes sont testées sur des données simulées puis sur un jeu réel de **courbes discrétisées** (3 classes, 20 variables).

![Frontières de décision](figures/04_frontieres_noyau_kppv.png)

## 🛠️ Méthodes

- **Noyau naïf** : $g_n(x) = \arg\max_c \sum_i \mathbf{1}\{\|X_i - x\| \le h\}\,\mathbf{1}\{Y_i = c\}$ ; si la boule est vide, on prend le plus proche voisin.
- **k-PPV** : vote majoritaire des *k* points les plus proches.
- **Choix des paramètres** : Hold-out (70 % / 30 %), V-Fold (v = 5), et V-Fold répétée 10 fois sur les données réelles pour stabiliser l'estimation. Quand plusieurs valeurs atteignent l'erreur minimale, on prend la valeur médiane de ce plateau.
- **Évaluation** : erreur de classification sur un jeu de test indépendant (données simulées) ou par validation croisée (données réelles).

## 📊 Données

1. **Simulées** : trois nuages gaussiens et deux croissants entrelacés (**Two Moons**), une structure non linéaire.
2. **Réelles (DataIM)** : 100 courbes étiquetées (classes 1, 2, 3) discrétisées en 20 points, et 100 courbes de test sans étiquette. *Ces données ont été fournies dans le cadre du cours et ne sont pas publiées ici.*

![Courbes DataIM](figures/05_courbes_dataim.png)

## ✅ Résultats

| Données | Classifieur | Paramètre retenu | Erreur |
|---|---|---|---|
| Two Moons (test indépendant de 1 000 points) | Noyau naïf | h = 0,3 | **0,3 %** |
| Two Moons (test indépendant de 1 000 points) | k-PPV | k = 8 | **0,2 %** |
| DataIM (V-Fold répétée 10 fois) | Noyau naïf | h = 0,5 | **0 %** |
| DataIM (V-Fold répétée 10 fois) | k-PPV | k = 7 | **0 %** |

- **Influence de h** : un *h* trop grand mélange les classes (sous-apprentissage) ; l'erreur sur DataIM passe de 0 % à plus de 40 % quand *h* dépasse 1.
- **Les deux méthodes sont équivalentes** sur ces données : les classes sont bien séparées, surtout entre les indices 5 et 10 des courbes.
- **Point d'attention** : en dimension 20, pour *h* = 0,3 la boule ne contient presque jamais de voisin (0,08 en moyenne). Le noyau naïf se ramène alors au plus proche voisin. La valeur retenue *h* = 0,5 contient en moyenne 6 voisins et correspond à un vrai vote.
- **Prédiction** des 100 courbes de test : 32 en classe 1, 37 en classe 2, 31 en classe 3 (`resultats/labels_predits.csv`).

| Influence de *h* (Two Moons) | Calibration sur DataIM |
|---|---|
| ![Influence de h](figures/02_influence_h.png) | ![Calibration](figures/06_calibration_dataim.png) |

## 💡 Limites et pistes

- Sensibilité au choix de *h* et **malédiction de la dimension** : en grande dimension, les distances se ressemblent et les boules se vident.
- Un **noyau gaussien** donnerait des frontières plus régulières ; une réduction de dimension (ACP) adaptée aux courbes pourrait aussi aider.

## ▶️ Reproduire l'analyse

```r
source("classification_noyau.R")   # lancer depuis le dossier du projet
```

Les parties sur données simulées tournent sans aucun fichier. La partie DataIM s'exécute si les fichiers `DataIM` et `DataIMTest` sont placés dans un dossier `data/`. Exécution : une dizaine de secondes.

## 📁 Structure

```
├── classification_noyau.R    # script complet
├── figures/                  # données, frontières de décision, courbes d'erreur
└── resultats/                # tableau de synthèse et labels prédits
```

## 👤 Auteur

**Islahoudine Ahamada** — Master Mathématiques appliquées, Université Côte d'Azur
[LinkedIn](https://www.linkedin.com/in/ahamada-islahoudine-979ab328a/)

*Projet d'apprentissage supervisé (M1 Mathématiques Ingénierie, Université Côte d'Azur).*

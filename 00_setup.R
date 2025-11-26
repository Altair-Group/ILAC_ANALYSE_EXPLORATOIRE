# ============================================================================
# SETUP - Configuration de l'environnement
# ============================================================================

# RENV : À exécuter UNE SEULE FOIS au début du projet
# install.packages("renv")
# renv::init(bare = TRUE)
# install.packages("remotes")
# remotes::install_github("dutangc/CASdatasets")
# install.packages(c("dplyr", "tidyr", "ggplot2", ...))
# Après avoir installé tous vos packages : renv::snapshot()

# Pour les participants qui clonent le repo : renv::restore()

# ----------------------------------------------------------------------------
# Philosophie de chargement des packages
# ----------------------------------------------------------------------------

# CHOIX : Compromis entre library() et notation explicite package::fonction()
#
# PACKAGES CHARGÉS (library) :
# - Utilisés intensivement dans tous les scripts (ggplot2, dplyr)
# - Permettent un code plus lisible et moins verbeux
# - Syntaxe pipe (%>%) naturelle avec dplyr
#
# PACKAGES EN NOTATION EXPLICITE (package::fonction) :
# - Utilisés ponctuellement ou pour fonctions spécifiques
# - Clarté sur l'origine de chaque fonction
# - Évite les conflits de noms (ex: filter existe dans dplyr ET stats)
# - Facilite la compréhension pour ceux qui ne connaissent pas tous les packages
#
# Exemples :
# - dplyr::filter(df, ...) → OK, clarté maximale
# - car::vif(model)        → OK, fonction spécifique peu utilisée
# - ggplot2::ggplot(...)   → LOURD, préférer library(ggplot2)

# ----------------------------------------------------------------------------
# Packages chargés (utilisés intensivement)
# ----------------------------------------------------------------------------

library(CASdatasets)  # Dataset freMTPLfreq
library(ggplot2)      # Visualisations (utilisé dans tous les scripts)
library(dplyr)        # Manipulation de données (pipe %>%, filter, select, etc.)

# ----------------------------------------------------------------------------
# Packages à utiliser avec notation explicite package::fonction()
# ----------------------------------------------------------------------------

# corrplot::corrplot()                       # Corrélogrammes
# GGally::ggpairs()                          # Matrices de scatter plots
# pheatmap::pheatmap()                       # Heatmaps
# vcd::mosaic(), vcd::assoc()                # Mosaicplots
# FactoMineR::PCA()                          # Analyse en Composantes Principales
# factoextra::fviz_pca_biplot()              # Visualisations ACP
# psych::describe()                          # Statistiques descriptives
# Hmisc::rcorr()                             # Corrélations avec significativité
# DescTools::CramerV(), DescTools::EtaSq()   # V de Cramér, Eta²
# nortest::ad.test()                         # Tests de normalité
# car::vif()                                 # Variance Inflation Factor
# boot::boot()                               # Bootstrap
# VIM::aggr()                                # Visualisation valeurs manquantes
# mice::mice()                               # Imputation multiple
# MASS::glm.nb()                             # GLM Binomiale Négative

# ----------------------------------------------------------------------------
# Chargement des données
# ----------------------------------------------------------------------------

data("freMTPLfreq")
df <- subset(freMTPLfreq, Exposure <=1 & Exposure >= 0)

# ----------------------------------------------------------------------------
# Paramètres globaux
# ----------------------------------------------------------------------------

theme_set(theme_minimal())
options(scipen = 999, digits = 2)
set.seed(42)

# Niveau de confiance pour les intervalles de confiance
confidence_level <- 0.95  # Par défaut 95%

cat("✓ Setup terminé !\n")
cat("✓ Packages chargés : CASdatasets, ggplot2, dplyr\n")
cat("✓ Autres packages : utiliser notation explicite package::fonction()\n")
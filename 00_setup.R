# ============================================================================
# SETUP
# ============================================================================

# ----------------------------------------------------------------------------
# Installation des packages requis
# ----------------------------------------------------------------------------

# Liste complète des packages utilisés dans ce projet
packages_required <- c(
  # Packages chargés avec library()
  "CASdatasets",    # Dataset freMTPLfreq (via GitHub)
  "ggplot2",        # Visualisations
  "dplyr",          # Manipulation de données

  # Packages utilisés avec notation explicite package::fonction()
  "tidyr",          # pivot_longer() pour pivoter les données
  "psych",          # describe()     pour statistiques descriptives
  "corrplot",       # corrplot()     pour corrélogrammes
  "fitdistrplus"    # descdist()     pour choix de distribution
)

# Vérifier et installer les packages manquants (sauf CASdatasets)
packages_to_install <- packages_required[!packages_required %in% installed.packages()[,"Package"]]
packages_to_install <- setdiff(packages_to_install, "CASdatasets")  # Exclure CASdatasets

if (length(packages_to_install) > 0) {
  cat("Installation des packages manquants :\n")
  cat(paste("-", packages_to_install, collapse = "\n"), "\n")
  install.packages(packages_to_install)
}

# CASdatasets doit être installé depuis GitHub
if (!"CASdatasets" %in% installed.packages()[,"Package"]) {
  cat("Installation de CASdatasets depuis GitHub...\n")
  if (!"remotes" %in% installed.packages()[,"Package"]) {
    install.packages("remotes")
  }
  remotes::install_github("dutangc/CASdatasets")
}

cat("✓ Tous les packages sont installés !\n\n")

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
# psych::describe()                          # Statistiques descriptives
# tidyr::pivot_longer()                      # Remodeler les données
# fitdistrplus::descdist()                   # Graphique de Cullen-Frey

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
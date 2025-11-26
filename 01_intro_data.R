# ============================================================================
# 01 - FONDAMENTAUX : TYPES DE VARIABLES ET EXPOSITION
# ============================================================================
# Contenu : Exploration initiale, identification des types, calcul fréquence
# ============================================================================

source("R/00_setup.R")

# ----------------------------------------------------------------------------
# FONCTIONS UTILITAIRES
# ----------------------------------------------------------------------------

# Identifier la nature de la variable (Numérique ou Catégorique)
identify_var_nature <- function(x) {
  if (is.numeric(x)) {
    return("Numérique")
  } else if (is.factor(x) || is.character(x)) {
    return("Catégorique")
  } else {
    return("Autre")
  }
}

# ----------------------------------------------------------------------------
# ÉTAPE 1 : EXPLORATION INITIALE DU DATASET
# ----------------------------------------------------------------------------

# Dimension du dataset
dim(df)

# Aperçu des premières lignes
head(df, 10)

# Structure des variables
str(df)

# Résumé statistique basique
summary(df)

# Vérification : ID uniques ?
n_unique_id <- length(unique(df$PolicyID))
n_total <- nrow(df)
print(n_unique_id == n_total)

# ----------------------------------------------------------------------------
# ÉTAPE 2 : CLASSIFICATION DES VARIABLES
# ----------------------------------------------------------------------------

# Définir manuellement les groupes pour chaque variable
groupes <- c(
  PolicyID = "ID",
  ClaimNb = "Sinistre",
  Exposure = "Temporel",
  Power = "Véhicule",
  CarAge = "Véhicule",
  DriverAge = "Conducteur",
  Brand = "Véhicule",
  Gas = "Véhicule",
  Region = "Géographie",
  Density = "Géographie"
)

# Classification des variables
var_classification <- data.frame(
  Groupe = groupes[names(df)],
  Variable = names(df),
  Type = sapply(df, function(x) class(x)[1]),
  Nature = sapply(df, identify_var_nature),
  stringsAsFactors = FALSE
)

# Ordre des groupes
ordre_groupes <- c("ID", "Temporel", "Contrat", "Conducteur",
                   "Véhicule", "Géographie", "Sinistre")
var_classification$Groupe <- factor(var_classification$Groupe, levels = ordre_groupes)
var_classification <- var_classification[order(var_classification$Groupe, var_classification$Variable), ]
rownames(var_classification) <- NULL

# Afficher la classification
print(var_classification)

# Export LaTeX
xtab_classification <- xtable::xtable(var_classification,
                                      caption = "Classification des variables du jeu de données",
                                      label = "tab:var_classification")
xtable::print.xtable(xtab_classification,
                     file = "outputs/tables/01_var_classification.tex",
                     include.rownames = FALSE,
                     caption.placement = "top",
                     booktabs = TRUE)

# ----------------------------------------------------------------------------
# ÉTAPE 3 : ANALYSE DU PORTEFEUILLE
# ----------------------------------------------------------------------------
# Exposition, sinistralité, et fréquence de sinistres

# --- 3.1 Distribution de l'exposition ---
# L'exposition mesure la durée de couverture (en fraction d'année)
# Exemple : 0.5 = 6 mois de couverture, 1 = 12 mois

exposure_summary <- cut(df$Exposure, breaks = seq(from = 0, to = 1, by = 1/12))
levels(exposure_summary) <- 1:12

exposure_df <- data.frame(Mois = exposure_summary) %>%
  count(Mois) %>%
  mutate(Pourcentage = round(100 * n / sum(n), 2))

p_exposure <- ggplot(exposure_df, aes(x = Mois, y = n)) +
  geom_bar(stat = "identity", fill = "#0072B2", alpha = 0.7) +
  geom_text(aes(label = paste0(Pourcentage, "%")), vjust = -0.5, size = 3) +
  labs(title = "Distribution de l'exposition",
       x = "Nombre de mois",
       y = "Nombre de polices") +
  ylim(0, max(exposure_df$n) * 1.1)
print(p_exposure)

ggsave("outputs/figures/01_exposure_distribution.pdf",
       plot = p_exposure, width = 10, height = 6)

# --- 3.2 Distribution du nombre de sinistres ---
# Variable réponse : nombre de sinistres (comptage : 0, 1, 2, 3, ...)

claimnb_df <- df %>%
  count(ClaimNb) %>%
  mutate(Pourcentage = round(100 * n / sum(n), 2))

p_claimnb <- ggplot(claimnb_df, aes(x = ClaimNb, y = n)) +
  geom_bar(stat = "identity", fill = "#D55E00", alpha = 0.7) +
  geom_text(aes(label = paste0(Pourcentage, "%")), vjust = -0.5, size = 3) +
  labs(title = "Distribution du nombre de sinistres",
       x = "Nombre de sinistres",
       y = "Nombre de polices") +
  ylim(0, max(claimnb_df$n) * 1.1) +
  scale_x_continuous(breaks = 0:max(df$ClaimNb))
print(p_claimnb)

ggsave("outputs/figures/01_claimnb_distribution.pdf",
       plot = p_claimnb, width = 10, height = 6)

# --- 3.3 Fréquence de sinistralité
# Formule : Fréquence = Total sinistres / Total exposition

freq_moyenne_globale <- sum(df$ClaimNb) / sum(df$Exposure)

cat(sprintf("\nFréquence moyenne globale : %.4f sinistres/an\n", freq_moyenne_globale))
cat(sprintf("Interprétation : environ 1 sinistre tous les %.1f ans\n\n", 1/freq_moyenne_globale))

# --- 3.3.1 IC classique ---

# Intervalle de confiance asymptotique (hypothèse Poisson)
# Sous hypothèse Poisson : Var[N] = E[N] = lambda
# IC asymptotique : lambda_hat ± z_(1-alpha/2) * sqrt(lambda_hat / n_eff)
# où n_eff = somme des expositions (exposition totale)

# Calcul du quantile normal
alpha <- 1 - confidence_level
z_alpha <- qnorm(1 - alpha/2)

n_eff <- sum(df$Exposure)
se_lambda <- sqrt(freq_moyenne_globale / n_eff)

ic_lower_classic <- freq_moyenne_globale - z_alpha * se_lambda
ic_upper_classic <- freq_moyenne_globale + z_alpha * se_lambda

cat("\n=== IC classique (approximation linéaire) ===\n")
cat(sprintf("Niveau de confiance : %.0f%%\n", confidence_level * 100))
cat(sprintf("Quantile normal z_(1-alpha/2) : %.4f\n", z_alpha))
cat(sprintf("SE(lambda) : %.6f\n", se_lambda))
cat(sprintf("IC classique : [%.4f, %.4f]\n", ic_lower_classic, ic_upper_classic))

# --- 3.3.2 IC via GLM Poisson ---

# Modèle GLM Poisson avec intercept seulement : log(lambda) = alpha
# Estimation par MLE
glm_model <- glm(ClaimNb ~ 1,
                 family = poisson(link = "log"),
                 offset = log(Exposure),
                 data = df)

# Coefficient alpha (intercept)
alpha_hat <- coef(glm_model)[1]
lambda_hat_glm <- exp(alpha_hat)

# Erreur standard de alpha
se_alpha <- summary(glm_model)$coefficients[1, "Std. Error"]

# IC pour alpha
ic_alpha_lower <- alpha_hat - z_alpha * se_alpha
ic_alpha_upper <- alpha_hat + z_alpha * se_alpha

# IC pour lambda par transformation exponentielle
ic_lower_glm <- exp(ic_alpha_lower)
ic_upper_glm <- exp(ic_alpha_upper)

cat("\n=== IC via GLM Poisson (transformation exponentielle) ===\n")
cat(sprintf("Alpha estimé : %.6f\n", alpha_hat))
cat(sprintf("Lambda via GLM : %.4f\n", lambda_hat_glm))
cat(sprintf("SE(alpha) : %.6f\n", se_alpha))
cat(sprintf("IC pour alpha : [%.6f, %.6f]\n", ic_alpha_lower, ic_alpha_upper))
cat(sprintf("IC pour lambda : [%.4f, %.4f]\n", ic_lower_glm, ic_upper_glm))

  

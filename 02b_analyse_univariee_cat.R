# ============================================================================
# 02b - ANALYSE DESCRIPTIVE UNIVARIÉE : VARIABLES CATÉGORIQUES
# ============================================================================
# Contenu : Statistiques descriptives et visualisations pour variables catégoriques
# ============================================================================

source("R/00_setup.R")

# ============================================================================
# 2.2 ANALYSE D'UNE VARIABLE CATÉGORIQUE
# ============================================================================

# ----------------------------------------------------------------------------
# PARAMÈTRES : CHOIX DE LA VARIABLE
# ----------------------------------------------------------------------------
var <- "Region"  # Options : Power, Brand, Gas, Region

# ----------------------------------------------------------------------------
# ÉTAPE 1 : STATISTIQUES DESCRIPTIVES
# ----------------------------------------------------------------------------

# Convertir en facteur si nécessaire
if (!is.factor(df[[var]])) {
  x <- as.factor(df[[var]])
} else {
  x <- df[[var]]
}

# Nombre d'observations et valeurs manquantes
n_obs <- length(x)
n_missing <- sum(is.na(x))

# Statistiques sur les catégories
n_categories <- length(levels(droplevels(x[!is.na(x)])))
freq_table <- table(x, useNA = "no")
most_frequent_cat <- names(which.max(freq_table))

# Créer table de statistiques
stats_cat_table <- data.frame(
  Statistique = c(
    "N obs.", "N manq.",
    "N catégories",
    "Mode"
  ),
  Valeur = c(
    n_obs, n_missing,
    n_categories,
    most_frequent_cat
  )
)

print(stats_cat_table)

# Export table LaTeX
# xtab_stats_cat <- xtable::xtable(stats_cat_table,
#                                   label = paste0("tab:stats_cat_", var),
#                                   digits = 2)
# xtable::print.xtable(xtab_stats_cat,
#                      file = paste0("outputs/tables/02_stats_cat_", var, ".tex"),
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# Table de distribution détaillée
freq_df <- data.frame(
  Catégorie = names(freq_table),
  Fréquence = as.numeric(freq_table),
  Pourcentage = round(100 * as.numeric(freq_table) / sum(freq_table), 2)
)
freq_df <- freq_df[order(-freq_df$Fréquence), ]

print(freq_df)

# ----------------------------------------------------------------------------
# ÉTAPE 2 : TRAITEMENT DES VALEURS MANQUANTES
# ----------------------------------------------------------------------------

# Paramètre de traitement
missing_action_cat <- "none"  # Options : "mode", "create_bucket", "none"

if (missing_action_cat != "none" && n_missing > 0) {
  if (missing_action_cat == "mode") {
    # Remplacer par le mode (catégorie la plus fréquente)
    x[is.na(x)] <- most_frequent_cat
    x <- factor(x, levels = levels(df[[var]]))
  } else if (missing_action_cat == "create_bucket") {
    # Créer une catégorie "Missing"
    x <- addNA(x)
    levels(x)[is.na(levels(x))] <- "Missing"
  }
}

# ----------------------------------------------------------------------------
# ÉTAPE 3 : VISUALISATION (AVANT TRAITEMENT OUTLIERS)
# ----------------------------------------------------------------------------

# Barplot de distribution
freq_df_plot <- data.frame(
  Catégorie = names(table(x)),
  Fréquence = as.numeric(table(x))
)
freq_df_plot$Pourcentage <- round(100 * freq_df_plot$Fréquence / sum(freq_df_plot$Fréquence), 1)
freq_df_plot <- freq_df_plot[order(-freq_df_plot$Fréquence), ]

p_bar <- ggplot(freq_df_plot, aes(x = reorder(Catégorie, -Fréquence), y = Fréquence)) +
  geom_bar(stat = "identity", fill = "#0072B2", alpha = 0.7) +
  geom_text(aes(label = paste0(Pourcentage, "%")), vjust = -0.5, size = 3) +
  labs(title = paste("Distribution de", var),
       x = var,
       y = "Nombre de sinistres") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(0, max(freq_df_plot$Fréquence) * 1.1)
print(p_bar)

# ggsave(paste0("outputs/figures/02_barplot_cat_", var, ".pdf"),
#        plot = p_bar, width = 10, height = 6)

# ----------------------------------------------------------------------------
# ÉTAPE 4 : DÉTECTION DES CATÉGORIES RARES (OUTLIERS)
# ----------------------------------------------------------------------------

# Calculer les fréquences
cat_freq <- table(x)
cat_pct <- 100 * cat_freq / sum(cat_freq)

# Détecter les catégories rares (< seuil)
rare_threshold_pct <- 1  # Seuil en pourcentage
rare_categories <- names(cat_pct[cat_pct < rare_threshold_pct])
n_rare_categories <- length(rare_categories)

# Table de détection
outliers_cat_table <- data.frame(
  Catégorie = names(cat_freq),
  Fréquence = as.numeric(cat_freq),
  Pourcentage = as.numeric(cat_pct),
  Rare = names(cat_freq) %in% rare_categories
)
outliers_cat_table <- outliers_cat_table[order(-outliers_cat_table$Fréquence), ]

print(outliers_cat_table)

# Export table LaTeX
# xtab_outliers_cat <- xtable::xtable(outliers_cat_table,
#                                      label = paste0("tab:outliers_cat_", var),
#                                      digits = c(0, 0, 0, 2, 0))
# xtable::print.xtable(xtab_outliers_cat,
#                      file = paste0("outputs/tables/02_outliers_cat_", var, ".tex"),
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# ----------------------------------------------------------------------------
# ÉTAPE 5 : TRAITEMENT DES CATÉGORIES RARES
# ----------------------------------------------------------------------------

# Paramètres de traitement
outlier_action_cat <- "none"  # Options : "group", "none"

if (outlier_action_cat == "none") {
  # Aucun traitement
  df[[paste0(var, "_clean")]] <- x
} else if (outlier_action_cat == "group") {
  # Regrouper les catégories rares dans "Autres"
  x_treated <- as.character(x)
  x_treated[x_treated %in% rare_categories] <- "Autres"
  df[[paste0(var, "_clean")]] <- factor(x_treated)
}

# ----------------------------------------------------------------------------
# ÉTAPE 6 : RELATION AVEC LA VARIABLE RÉPONSE (après traitement)
# ----------------------------------------------------------------------------

# Fréquence de sinistralité du portefeuille
portfolio_freq <- sum(df$ClaimNb) / sum(df$Exposure)

# Résumé par catégorie avec IC 95%
var_summary_cat <- df %>%
  group_by(.data[[paste0(var, "_clean")]]) %>%
  summarize(
    Total_Exposure = sum(Exposure, na.rm = TRUE),
    N_Observations = n(),
    N_Claims = sum(ClaimNb, na.rm = TRUE),
    Claim_Frequency = sum(ClaimNb, na.rm = TRUE) / sum(Exposure, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    # Intervalle de confiance asymptotique (hypothèse Poisson)
    # IC : lambda_hat ± z_(1-alpha/2) * sqrt(lambda_hat / n_eff)
    IC_Lower = Claim_Frequency - z_alpha * sqrt(Claim_Frequency / Total_Exposure),
    IC_Upper = Claim_Frequency + z_alpha * sqrt(Claim_Frequency / Total_Exposure)
  ) %>%
  ungroup()

print(var_summary_cat)

# Distribution pondérée par Exposure
p_exposure_cat <- ggplot(var_summary_cat,
                         aes(x = reorder(.data[[paste0(var, "_clean")]], -Total_Exposure),
                             y = Total_Exposure,
                             fill = .data[[paste0(var, "_clean")]])) +
  geom_bar(stat = "identity", alpha = 0.7) +
  geom_text(aes(label = round(Total_Exposure, 0)), vjust = -0.5, size = 3) +
  labs(title = paste("Distribution de l'exposition de", var),
       x = var,
       y = "Exposition (années)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")
print(p_exposure_cat)

# ggsave(paste0("outputs/figures/02_exposure_cat_", var, "_", outlier_action_cat, ".pdf"),
#        plot = p_exposure_cat, width = 10, height = 6)

# Fréquence de sinistres par catégorie avec IC 95%
p_freq_cat <- ggplot(var_summary_cat,
                     aes(x = reorder(.data[[paste0(var, "_clean")]], -Claim_Frequency),
                         y = Claim_Frequency,
                         fill = .data[[paste0(var, "_clean")]])) +
  geom_bar(stat = "identity", alpha = 0.7) +
  geom_errorbar(aes(ymin = IC_Lower, ymax = IC_Upper),
                width = 0.2, linewidth = 0.8, color = "black") +
  geom_hline(yintercept = portfolio_freq, color = "red", linetype = "dashed", linewidth = 1) +
  geom_text(aes(label = sprintf("%.4f", Claim_Frequency)), vjust = -2.5, size = 3) +
  annotate("text", x = 1, y = portfolio_freq * 1.05,
           label = sprintf("Fréq. globale: %.4f", portfolio_freq),
           color = "red", hjust = 0, size = 3.5) +
  labs(title = paste("Fréquence de sinistres de", var),
       x = var,
       y = "Fréquence observée (ClaimNb/Exposure)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")
print(p_freq_cat)

# ggsave(paste0("outputs/figures/02_freq_cat_", var, "_", outlier_action_cat, ".pdf"),
#        plot = p_freq_cat, width = 10, height = 6)

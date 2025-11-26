# ============================================================================
# 02a - ANALYSE DESCRIPTIVE UNIVARIÉE : VARIABLES NUMÉRIQUES
# ============================================================================
# Contenu : Statistiques descriptives et visualisations pour variables numériques
# ============================================================================

source("R/00_setup.R")

# ============================================================================
# 2.1 ANALYSE D'UNE VARIABLE NUMÉRIQUE
# ============================================================================

# ----------------------------------------------------------------------------
# PARAMÈTRES : CHOIX DE LA VARIABLE
# ----------------------------------------------------------------------------
var <- "Density"  # Options : DriverAge, CarAge, Density

# ----------------------------------------------------------------------------
# ÉTAPE 1 : STATISTIQUES DESCRIPTIVES
# ----------------------------------------------------------------------------

# Statistiques de position, dispersion, et forme
stats_desc <- psych::describe(df[[var]])

# Nombre d'observations et valeurs manquantes
n_obs <- length(df[[var]])
n_missing <- sum(is.na(df[[var]]))

# Calculer le mode (valeur la plus fréquente)
mode_val <- as.numeric(names(sort(table(df[[var]]), decreasing = TRUE)[1]))

# Calculer les statistiques
stats_values <- c(
  # Valeurs manquantes
  n_obs,
  n_missing,
  # Position
  stats_desc$mean,
  stats_desc$median,
  mode_val,
  quantile(df[[var]], 0.25, na.rm = TRUE),
  quantile(df[[var]], 0.75, na.rm = TRUE),
  stats_desc$min,
  stats_desc$max,
  # Dispersion
  stats_desc$sd,
  stats_desc$mad,
  IQR(df[[var]], na.rm = TRUE),
  stats_desc$max - stats_desc$min,
  # Forme
  stats_desc$skew,
  stats_desc$kurtosis
)

# Créer table pour cette variable
stats_table <- data.frame(
  Statistique = c(
    "N obs.", "N manq.",
    "Moyenne", "Médiane", "Mode",
    "Q1", "Q3", "Min", "Max",
    "Écart-type", "MAD", "IQR", "Étendue",
    "Asymétrie", "Aplatissement"
  ),
  Valeur = stats_values
)

print(stats_table)

# Export table LaTeX
# xtab_stats <- xtable::xtable(stats_table,
#                               label = paste0("tab:stats_", var),
#                               digits = 2)
# xtable::print.xtable(xtab_stats,
#                      file = paste0("outputs/tables/02_stats_", var, ".tex"),
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# ----------------------------------------------------------------------------
# ÉTAPE 2 : TRAITEMENT DES VALEURS MANQUANTES
# ----------------------------------------------------------------------------

# Paramètre de traitement
missing_action <- "none"  # Options : "median", "mean", "mode", "none"

x <- df[[var]]

if (missing_action != "none" && n_missing > 0) {
  if (missing_action == "median") {
    x <- ifelse(is.na(x), median(x, na.rm = TRUE), x)
  } else if (missing_action == "mean") {
    x <- ifelse(is.na(x), mean(x, na.rm = TRUE), x)
  } else if (missing_action == "mode") {
    # Mode = valeur la plus fréquente
    mode_val <- as.numeric(names(sort(table(x), decreasing = TRUE)[1]))
    x <- ifelse(is.na(x), mode_val, x)
  }
}

# ----------------------------------------------------------------------------
# ÉTAPE 3 : VISUALISATIONS (AVANT TRAITEMENT OUTLIERS)
# ----------------------------------------------------------------------------

# Histogramme + Estimateur à noyau (KDE)
# Nombre de bins selon la règle de Sturges : J = 1 + log2(n)
n_bins <- 1 + floor(log2(nrow(df)))

p_hist_raw <- ggplot(df, aes(x = x)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = n_bins, fill = "#0072B2", alpha = 0.7, color = NA) +
  geom_density(aes(color = "Estimateur à noyau"),
               linewidth = 1, adjust = 1.5, key_glyph = "path") +
  scale_color_manual(values = c("Estimateur à noyau" = "red")) +
  labs(title = paste("Distribution de", var),
       x = var,
       y = "Densité",
       color = NULL) +
  theme(legend.position = c(0.95, 0.95),
        legend.justification = c(1, 1),
        legend.background = element_blank(),
        legend.key = element_blank())
print(p_hist_raw)

# ggsave(paste0("outputs/figures/02_hist_raw_", var, ".pdf"),
#        plot = p_hist_raw, width = 8, height = 5)

# Boxplot
p_box <- ggplot(df, aes(y = x)) +
  geom_boxplot(fill = "#D55E00", alpha = 0.7) +
  labs(title = paste("Boxplot de", var),
       y = var) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
print(p_box)

# ggsave(paste0("outputs/figures/02_boxplot_", var, ".pdf"),
#        plot = p_box, width = 8, height = 5)

# Violin plot
p_violin <- ggplot(df, aes(x = "", y = x)) +
  geom_violin(fill = "#009E73", alpha = 0.7) +
  geom_boxplot(width = 0.1, fill = "white", alpha = 0.7) +
  labs(title = paste("Violin plot de", var),
       x = "",
       y = var) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
print(p_violin)

# ggsave(paste0("outputs/figures/02_violin_", var, ".pdf"),
#        plot = p_violin, width = 8, height = 10)

# ----------------------------------------------------------------------------
# ÉTAPE 4 : DÉTECTION DES OUTLIERS (3 MÉTHODES)
# ----------------------------------------------------------------------------

n <- sum(!is.na(x))

# Méthode 1: Règle IQR
Q1 <- quantile(x, 0.25, na.rm = TRUE)
Q3 <- quantile(x, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
lower_iqr <- Q1 - 1.5 * IQR_val
upper_iqr <- Q3 + 1.5 * IQR_val
outliers_iqr <- x < lower_iqr | x > upper_iqr
n_outliers_iqr <- sum(outliers_iqr, na.rm = TRUE)
pct_outliers_iqr <- 100 * n_outliers_iqr / n

# Méthode 2: Z-score
mean_x <- mean(x, na.rm = TRUE)
sd_x <- sd(x, na.rm = TRUE)
lower_z <- mean_x - 3 * sd_x
upper_z <- mean_x + 3 * sd_x
z_scores <- abs((x - mean_x) / sd_x)
outliers_z <- z_scores > 3
n_outliers_z <- sum(outliers_z, na.rm = TRUE)
pct_outliers_z <- 100 * n_outliers_z / n

# Méthode 3: Robust Z-score (médiane + MAD)
median_x <- median(x, na.rm = TRUE)
mad_x <- mad(x, na.rm = TRUE)  # Déjà normalisé avec constante 1.4826
lower_rz <- median_x - 3 * mad_x
upper_rz <- median_x + 3 * mad_x
robust_z_scores <- abs((x - median_x) / mad_x)
outliers_rz <- robust_z_scores > 3
n_outliers_rz <- sum(outliers_rz, na.rm = TRUE)
pct_outliers_rz <- 100 * n_outliers_rz / n

# Créer table récapitulative pour cette variable
# Ajuster les bornes pour ne pas dépasser min/max observés
min_x <- min(x, na.rm = TRUE)
max_x <- max(x, na.rm = TRUE)

# Calculer quantiles 1% et 99%
q01 <- quantile(x, 0.01, na.rm = TRUE)
q99 <- quantile(x, 0.99, na.rm = TRUE)

outliers_table <- data.frame(
  Méthode = c("IQR", "Z-score", "Robust Z-score"),
  Borne_inf = c(max(lower_iqr, min_x), max(lower_z, min_x), max(lower_rz, min_x)),
  Borne_sup = c(min(upper_iqr, max_x), min(upper_z, max_x), min(upper_rz, max_x)),
  Q_01 = rep(q01, 3),
  Q_99 = rep(q99, 3),
  Nombre = c(n_outliers_iqr, n_outliers_z, n_outliers_rz),
  Pourcentage = c(pct_outliers_iqr, pct_outliers_z, pct_outliers_rz)
)

print(outliers_table)

# Export table LaTeX
# xtab_outliers <- xtable::xtable(outliers_table,
#                                 label = paste0("tab:outliers_", var),
#                                 digits = c(2, 2, 2, 2, 2, 2, 0, 2))
# xtable::print.xtable(xtab_outliers,
#                      file = paste0("outputs/tables/02_outliers_", var, ".tex"),
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# ----------------------------------------------------------------------------
# ÉTAPE 5 : TRAITEMENT DES OUTLIERS
# ----------------------------------------------------------------------------
# Ajuster manuellement selon la table de détection ci-dessus

outlier_method <- "RobustZ"  # Options : "IQR", "Zscore", "RobustZ"
outlier_action <- "none"     # Options : "winsorize", "remove", "capping", "none"
winsorize_quantiles <- c(0.05, 0.95)  # Si winsorize : quantiles limites

# Sélectionner les outliers selon la méthode choisie
outliers_selected <- switch(outlier_method,
                            "IQR" = outliers_iqr,
                            "Zscore" = outliers_z,
                            "RobustZ" = outliers_rz,
                            outliers_rz)  # Par défaut

# Définir les bornes de capping selon la méthode
bounds <- switch(outlier_method,
                 "IQR" = c(lower_iqr, upper_iqr),
                 "Zscore" = c(lower_z, upper_z),
                 "RobustZ" = c(lower_rz, upper_rz),
                 c(lower_rz, upper_rz))  # Par défaut

# Appliquer le traitement
if (outlier_action == "none") {
  # Aucun traitement
  df[[paste0(var, "_clean")]] <- x
} else if (outlier_action == "winsorize") {
  # Winsorisation aux quantiles
  q_lower <- quantile(x, winsorize_quantiles[1], na.rm = TRUE)
  q_upper <- quantile(x, winsorize_quantiles[2], na.rm = TRUE)
  df[[paste0(var, "_clean")]] <- pmax(pmin(x, q_upper), q_lower)
} else if (outlier_action == "capping") {
  # Capping aux bornes de la méthode de détection sélectionnée
  df[[paste0(var, "_clean")]] <- pmax(pmin(x, bounds[2]), bounds[1])
} else if (outlier_action == "remove") {
  # Suppression (mettre NA)
  df[[paste0(var, "_clean")]] <- ifelse(outliers_selected, NA, x)
}

# ----------------------------------------------------------------------------
# ÉTAPE 6 : RELATION AVEC LA VARIABLE RÉPONSE (après traitement)
# ----------------------------------------------------------------------------

# Distribution pondérée par Exposure
p_exposure <- ggplot(df, aes(x = .data[[paste0(var, "_clean")]], y = Exposure)) +
  stat_summary(fun = "sum", geom = "bar", fill = "#009E73", alpha = 0.7) +
  labs(title = paste("Distribution de l'exposition de", var),
       x = var,
       y = "Exposition (en années)")
print(p_exposure)

# ggsave(paste0("outputs/figures/02_exposure_", var, "_", outlier_action, ".pdf"),
#        plot = p_exposure, width = 8, height = 5)

# 2. Relation avec fréquence moyenne de sinistres
# Créer bins pour la variable continue
var_summary <- df %>%
  group_by(.data[[paste0(var, "_clean")]]) %>%
  summarize(
    totalExposure = sum(Exposure, na.rm = TRUE),
    Number.Observations = n(),
    Number.Claims = sum(ClaimNb, na.rm = TRUE),
    Obs.Claim.Freq = sum(ClaimNb, na.rm = TRUE) / sum(Exposure, na.rm = TRUE),
    .groups = "drop"
  )

p_freq <- ggplot(var_summary, aes(x = .data[[paste0(var, "_clean")]], y = Obs.Claim.Freq)) +
  geom_point(aes(color = "Observations"), size = 2) +
  geom_smooth(aes(color = "Lissage"), method = "loess", formula = y ~ x, se = TRUE, alpha = 0.2) +
  scale_color_manual(name = "",
                     values = c("Observations" = "#D55E00", "Lissage" = "#0072B2")) +
  labs(title = paste("Fréquence de sinistres de", var),
       x = var,
       y = "Fréquence observée (ClaimNb/Exposure)") +
  theme(legend.position = c(0.95, 0.95),
        legend.justification = c("right", "top"))
print(p_freq)

# ggsave(paste0("outputs/figures/02_freq_", var, "_", outlier_action, ".pdf"),
#        plot = p_freq, width = 8, height = 5)

# ----------------------------------------------------------------------------
# ÉTAPE 7 (OPTIONNEL) : VERSION BINNÉE PAR QUANTILES
# ----------------------------------------------------------------------------
# Utile si trop de valeurs uniques (décommenter si nécessaire)

# Paramètre : nombre de bins
n_quantiles <- 10  # 10 = déciles, 20 = vingtiles, etc.

# Créer bins par quantiles
df[[paste0(var, "_binned")]] <- cut(
  df[[paste0(var, "_clean")]],
  breaks = quantile(df[[paste0(var, "_clean")]],
                   probs = seq(0, 1, by = 1/n_quantiles),
                   na.rm = TRUE),
  include.lowest = TRUE
)

# Distribution pondérée par Exposure (version binnée)
# Calculer d'abord l'exposition par bin pour les labels
exposure_by_bin <- df %>%
  group_by(.data[[paste0(var, "_binned")]]) %>%
  summarize(Total_Exposure = sum(Exposure, na.rm = TRUE), .groups = "drop")

p_exposure_binned <- ggplot(exposure_by_bin,
                             aes(x = .data[[paste0(var, "_binned")]],
                                 y = Total_Exposure)) +
  geom_bar(stat = "identity", fill = "#009E73", alpha = 0.7) +
  geom_text(aes(label = round(Total_Exposure, 0)), vjust = -0.5, size = 3) +
  labs(title = paste("Distribution de l'exposition (binnée) de", var),
       x = paste(var, "- Bins par quantiles"),
       y = "Exposition (années)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(0, max(exposure_by_bin$Total_Exposure) * 1.1)
print(p_exposure_binned)

# ggsave(paste0("outputs/figures/02_exposure_binned_", var, "_", outlier_action, ".pdf"),
#        plot = p_exposure_binned, width = 10, height = 6)

# Relation avec fréquence moyenne de sinistres (version binnée)
var_summary_binned <- df %>%
  group_by(.data[[paste0(var, "_binned")]]) %>%
  summarize(
    totalExposure = sum(Exposure, na.rm = TRUE),
    Number.Observations = n(),
    Number.Claims = sum(ClaimNb, na.rm = TRUE),
    Obs.Claim.Freq = sum(ClaimNb, na.rm = TRUE) / sum(Exposure, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    # Intervalle de confiance asymptotique (hypothèse Poisson)
    # IC : lambda_hat ± z_(1-alpha/2) * sqrt(lambda_hat / n_eff)
    IC_Lower = Obs.Claim.Freq - z_alpha * sqrt(Obs.Claim.Freq / totalExposure),
    IC_Upper = Obs.Claim.Freq + z_alpha * sqrt(Obs.Claim.Freq / totalExposure)
  ) %>%
  ungroup()

p_freq_binned <- ggplot(var_summary_binned,
                        aes(x = .data[[paste0(var, "_binned")]], y = Obs.Claim.Freq)) +
  geom_col(fill = "#D55E00", alpha = 0.7) +
  geom_errorbar(aes(ymin = IC_Lower, ymax = IC_Upper),
                width = 0.2, linewidth = 0.8, color = "black") +
  geom_text(aes(label = sprintf("%.4f", Obs.Claim.Freq)), vjust = -2.5, size = 3) +
  labs(title = paste("Fréquence de sinistres (binnée) de", var),
       x = paste(var, "- Bins par quantiles"),
       y = "Fréquence observée (ClaimNb/Exposure)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ylim(0, max(var_summary_binned$IC_Upper) * 1.15)
print(p_freq_binned)

# ggsave(paste0("outputs/figures/02_freq_binned_", var, "_", outlier_action, ".pdf"),
#        plot = p_freq_binned, width = 10, height = 6)

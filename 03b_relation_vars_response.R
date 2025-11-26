# ============================================================================
# 03b - RELATION VARIABLES EXPLICATIVES ↔ VARIABLE RÉPONSE
# ============================================================================
# Contenu : LR test et Pseudo-R² pour identifier les variables liées à ClaimNb
# ============================================================================

source("R/00_setup.R")

# ============================================================================
# 4.1 TOUTES VARIABLES vs ClaimNb (via Pseudo-R² GLM Poisson)
# ============================================================================

# --- 4.1.1 Définir les variables ---

num_vars <- c("DriverAge", "CarAge", "Density")
cat_vars <- c("Power", "Brand", "Gas", "Region")
all_vars <- c(num_vars, cat_vars)

# --- 4.1.2 Traitement des outliers (réutilisation des variables _clean) ---

# Traitement variables numériques (Robust Z-score + Capping si < 1%)
for (var in num_vars) {
  x <- df[[var]]
  n <- sum(!is.na(x))
  median_x <- median(x, na.rm = TRUE)
  mad_x <- mad(x, na.rm = TRUE)
  lower_rz <- median_x - 3 * mad_x
  upper_rz <- median_x + 3 * mad_x
  robust_z_scores <- abs((x - median_x) / mad_x)
  outliers_rz <- robust_z_scores > 3
  n_outliers_rz <- sum(outliers_rz, na.rm = TRUE)
  pct_outliers_rz <- 100 * n_outliers_rz / n

  if (pct_outliers_rz < 1.0) {
    df[[paste0(var, "_clean")]] <- pmax(pmin(x, upper_rz), lower_rz)
    cat(sprintf("%s : Capping appliqué (%d outliers, %.2f%%)\n", var, n_outliers_rz, pct_outliers_rz))
  } else {
    df[[paste0(var, "_clean")]] <- x
    cat(sprintf("%s : Aucun traitement (>1%% d'outliers)\n", var))
  }
}

# Traitement variables catégoriques (< 1% → "Autres")
for (var in cat_vars) {
  x <- df[[var]]
  if (!is.factor(x)) x <- as.factor(x)
  cat_freq <- table(x)
  cat_pct <- 100 * cat_freq / sum(cat_freq)
  rare_categories <- names(cat_pct[cat_pct < 1])
  n_rare_categories <- length(rare_categories)

  if (n_rare_categories > 0) {
    x_treated <- as.character(x)
    x_treated[x_treated %in% rare_categories] <- "Autres"
    df[[paste0(var, "_clean")]] <- factor(x_treated)
    cat(sprintf("%s : %d catégories rares groupées dans 'Autres'\n", var, n_rare_categories))
  } else {
    df[[paste0(var, "_clean")]] <- x
    cat(sprintf("%s : Aucun traitement nécessaire\n", var))
  }
}

# --- 4.1.3 Modèle null (intercept + offset seulement) ---

temp_df_null <- df[, c("ClaimNb", "Exposure")]
temp_df_null <- temp_df_null[complete.cases(temp_df_null), ]

glm_null <- glm(ClaimNb ~ 1, data = temp_df_null, family = poisson(link = "log"),
                offset = log(Exposure))

loglik_null <- as.numeric(logLik(glm_null))

cat(sprintf("\nModèle null : logL = %.2f\n", loglik_null))

# --- 4.1.4 LR test et Pseudo-R² pour chaque variable (univarié) ---

# Initialiser le dataframe des résultats
pseudo_r2_results <- data.frame(
  Variable = character(),
  Type = character(),
  logL = numeric(),
  Pseudo_R2 = numeric(),
  P_value = character(),
  stringsAsFactors = FALSE
)

for (var in all_vars) {

  # Déterminer le type de variable
  var_type <- ifelse(var %in% num_vars, "Numérique", "Catégorique")

  # Préparer les données avec variables nettoyées
  var_clean <- paste0(var, "_clean")
  temp_df <- df[, c("ClaimNb", "Exposure", var_clean)]
  colnames(temp_df)[3] <- var
  temp_df <- temp_df[complete.cases(temp_df), ]

  # Convertir en facteur si catégorique
  if (var_type == "Catégorique") {
    temp_df[[var]] <- as.factor(temp_df[[var]])
  }

  # Ajuster le GLM Poisson univarié avec offset
  formula_glm <- as.formula(paste("ClaimNb ~", var))
  glm_model <- glm(formula_glm, data = temp_df, family = poisson(link = "log"),
                   offset = log(Exposure))

  # logL du modèle
  loglik_model <- as.numeric(logLik(glm_model))

  # Pseudo-R² de McFadden
  pseudo_r2 <- 1 - (loglik_model / loglik_null)

  # Test de rapport de vraisemblances (LRT)
  # Comparer modèle avec variable vs modèle null
  lrt_test <- anova(glm_null, glm_model, test = "LRT")
  p_value <- lrt_test$`Pr(>Chi)`[2]
  
  # Ajouter au dataframe
  pseudo_r2_results <- rbind(pseudo_r2_results, data.frame(
    Variable = var,
    Type = var_type,
    logL = round(loglik_model, 2),
    Pseudo_R2 = round(pseudo_r2, 4),
    P_value = ifelse(p_value < 0.0001, "< 0.0001", sprintf("%.4f", p_value)),
    stringsAsFactors = FALSE
  ))
}

# --- 4.1.4 Ordonner par Pseudo-R² décroissant ---

pseudo_r2_results <- pseudo_r2_results[order(-pseudo_r2_results$Pseudo_R2), ]
print(pseudo_r2_results)

# Export LaTeX ---
# pseudo_r2_export <- pseudo_r2_results[, c("Variable", "Type", "P_value", "Pseudo_R2")]
# xtab_pseudo_r2 <- xtable::xtable(pseudo_r2_export,
#                                   label = "tab:pseudo_r2_response",
#                                   digits = c(0, 0, 0, 0, 4))
# xtable::print.xtable(xtab_pseudo_r2,
#                      file = "outputs/tables/03b_pseudo_r2_response.tex",
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

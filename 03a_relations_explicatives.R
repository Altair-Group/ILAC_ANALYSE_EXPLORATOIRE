# ============================================================================
# 03a - RELATIONS ENTRE VARIABLES EXPLICATIVES
# ============================================================================
# Contenu : Détection des redondances
# ============================================================================

source("R/00_setup.R")

# ============================================================================
# 5.1 RELATIONS NUMÉRIQUES ↔ NUMÉRIQUES
# ============================================================================

# --- 5.1.1 Sélection des variables numériques ---

num_vars <- c("DriverAge", "CarAge", "Density")

# --- 5.1.2 Traitement des outliers (Robust Z-score + Capping si < 1%) ---

for (var in num_vars) {
  x <- df[[var]]
  n <- sum(!is.na(x))

  # Robust Z-score (médiane + MAD)
  median_x <- median(x, na.rm = TRUE)
  mad_x <- mad(x, na.rm = TRUE)
  lower_rz <- median_x - 3 * mad_x
  upper_rz <- median_x + 3 * mad_x
  robust_z_scores <- abs((x - median_x) / mad_x)
  outliers_rz <- robust_z_scores > 3
  n_outliers_rz <- sum(outliers_rz, na.rm = TRUE)
  pct_outliers_rz <- 100 * n_outliers_rz / n

  cat(sprintf("\n%s : %d outliers (%.2f%%) - ", var, n_outliers_rz, pct_outliers_rz))

  # Appliquer capping si < 1% d'outliers
  if (pct_outliers_rz < 1.0) {
    df[[paste0(var, "_clean")]] <- pmax(pmin(x, upper_rz), lower_rz)
    cat("Capping appliqué\n")
  } else {
    df[[paste0(var, "_clean")]] <- x
    cat("Aucun traitement (>1% d'outliers)\n")
  }
}

# Créer dataframe avec variables nettoyées
num_vars_clean <- paste0(num_vars, "_clean")
df_num <- df[, num_vars_clean]
colnames(df_num) <- num_vars

# --- 5.1.3 Matrices de corrélation ---

# Corrélation de Pearson
cor_pearson <- cor(df_num, method = "pearson", use = "complete.obs")
print(round(cor_pearson, 3))

# Corrélation de Spearman
cor_spearman <- cor(df_num, method = "spearman", use = "complete.obs")
print(round(cor_spearman, 3))

# --- 5.1.4 Corrélogrammes (avec couleurs) ---

# Corrélogramme Pearson
corrplot::corrplot(cor_pearson,
                   method = "color",
                   type = "upper",
                   addCoef.col = "black",
                   tl.col = "black",
                   tl.srt = 45,
                   title = "Corrélogramme - Pearson",
                   mar = c(0, 0, 2, 0))

# Sauvegarder en PDF
# dev.copy2pdf(file = "outputs/figures/03_correlogramme_pearson.pdf",
#              width = 8, height = 8)

# Corrélogramme Spearman
corrplot::corrplot(cor_spearman,
                   method = "color",
                   type = "upper",
                   addCoef.col = "black",
                   tl.col = "black",
                   tl.srt = 45,
                   title = "Corrélogramme - Spearman",
                   mar = c(0, 0, 2, 0))

# Sauvegarder en PDF
# dev.copy2pdf(file = "outputs/figures/03_correlogramme_spearman.pdf",
#              width = 8, height = 8)

# --- 5.1.4 Scatter plots individuels pour chaque paire ---

# Boucle sur toutes les paires (i < j pour éviter doublons)
for (i in 1:(length(num_vars)-1)) {
  for (j in (i+1):length(num_vars)) {
    var_x <- num_vars[i]
    var_y <- num_vars[j]

    # Récupérer les corrélations
    cor_p <- cor_pearson[var_x, var_y]
    cor_s <- cor_spearman[var_x, var_y]

    # Créer le scatter plot
    p_scatter <- ggplot(df_num, aes(x = .data[[var_x]], y = .data[[var_y]])) +
      geom_point(alpha = 0.2, size = 0.5) +
      labs(title = sprintf("%s vs %s", var_x, var_y),
           x = var_x, y = var_y)
    print(p_scatter)

    # Sauvegarder
    # filename <- sprintf("outputs/figures/03_scatter_%s_%s.pdf", var_x, var_y)
    # ggsave(filename, plot = p_scatter, width = 7, height = 6)

  }
}

# --- 5.1.5 Tests t de Student sur les corrélations ---

# Initialiser le dataframe des résultats
correlation_tests <- data.frame(
  Variable1 = character(),
  Variable2 = character(),
  r = numeric(),
  t_stat = numeric(),
  P_value = character(),
  stringsAsFactors = FALSE
)

# Calculer les tests pour chaque paire (i < j pour éviter doublons)
n_num <- length(num_vars)
for (i in 1:(n_num-1)) {
  for (j in (i+1):n_num) {
    var_x <- num_vars[i]
    var_y <- num_vars[j]

    # Données complètes
    temp_df <- df_num[complete.cases(df_num[, c(i, j)]), ]

    # Régresser variable y sur variable x
    lm_model <- lm(temp_df[, j] ~ temp_df[, i])
    summary_lm <- summary(lm_model)

    # Extraire statistiques
    t_stat <- summary_lm$coefficients[2, 3]  # statistique t de la pente
    p_value <- summary_lm$coefficients[2, 4]  # p-value de la pente
    correlation <- cor_pearson[var_x, var_y]

    # Ajouter au dataframe
    correlation_tests <- rbind(correlation_tests, data.frame(
      Variable1 = var_x,
      Variable2 = var_y,
      r = round(correlation, 4),
      t_stat = round(t_stat, 3),
      P_value = ifelse(p_value < 0.0001, "< 0.0001",
                      sprintf("%.4f", p_value))
    ))
  }
}

print(correlation_tests)

# Export LaTeX
# correlation_export <- correlation_tests[, c("Variable1", "Variable2", "P_value", "r")]
# xtab_corr_tests <- xtable::xtable(correlation_export,
#                                    label = "tab:correlation_tests")
# xtable::print.xtable(xtab_corr_tests,
#                      file = "outputs/tables/03_correlation_tests.tex",
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# ============================================================================
# 5.2 RELATIONS CATÉGORIQUES ↔ CATÉGORIQUES
# ============================================================================

# --- 5.2.1 Sélection des variables catégoriques ---

cat_vars <- c("Power", "Brand", "Gas", "Region")

# --- 5.2.2 Traitement des catégories rares (< 1% → "Autres") ---

for (var in cat_vars) {
  x <- df[[var]]

  # Convertir en facteur si nécessaire
  if (!is.factor(x)) {
    x <- as.factor(x)
  }

  # Calculer les fréquences
  cat_freq <- table(x)
  cat_pct <- 100 * cat_freq / sum(cat_freq)

  # Détecter les catégories rares (< 1%)
  rare_threshold_pct <- 1
  rare_categories <- names(cat_pct[cat_pct < rare_threshold_pct])
  n_rare_categories <- length(rare_categories)

  cat(sprintf("\n%s : %d catégories rares (< 1%%) - ", var, n_rare_categories))

  # Regrouper les catégories rares dans "Autres"
  if (n_rare_categories > 0) {
    x_treated <- as.character(x)
    x_treated[x_treated %in% rare_categories] <- "Autres"
    df[[paste0(var, "_clean")]] <- factor(x_treated)
    cat("Groupées dans 'Autres'\n")
  } else {
    df[[paste0(var, "_clean")]] <- x
    cat("Aucun traitement nécessaire\n")
  }
}

# Créer dataframe avec variables nettoyées
cat_vars_clean <- paste0(cat_vars, "_clean")
df_cat <- df[, cat_vars_clean]
colnames(df_cat) <- cat_vars

# --- 5.2.3 Matrice de V de Cramér et Tests du Chi² ---

# Initialiser la matrice et le dataframe de résultats
n_cat <- length(cat_vars)
cramer_matrix <- matrix(NA, nrow = n_cat, ncol = n_cat,
                        dimnames = list(cat_vars, cat_vars))

chi2_results <- data.frame(
  Variable1 = character(),
  Variable2 = character(),
  Chi2 = numeric(),
  DDL = integer(),
  P_value = character(),
  V_Cramer = numeric(),
  stringsAsFactors = FALSE
)

# Calculer V de Cramér et stocker les résultats Chi² pour chaque paire
for (i in 1:n_cat) {
  for (j in 1:n_cat) {
    if (i == j) {
      cramer_matrix[i, j] <- 1  # V(X,X) = 1
    } else if (i < j) {
      # Table de contingence
      cont_table <- table(df_cat[[i]], df_cat[[j]])
      # Test du Chi²
      chi2_test <- chisq.test(cont_table)
      # V de Cramér
      n_obs <- sum(cont_table)
      min_dim <- min(nrow(cont_table) - 1, ncol(cont_table) - 1)
      v_cramer <- sqrt(chi2_test$statistic / (n_obs * min_dim))
      cramer_matrix[i, j] <- v_cramer
      cramer_matrix[j, i] <- v_cramer  # Symétrique

      # Stocker les résultats du test Chi²
      chi2_results <- rbind(chi2_results, data.frame(
        Variable1 = cat_vars[i],
        Variable2 = cat_vars[j],
        Chi2 = as.numeric(chi2_test$statistic),
        DDL = chi2_test$parameter,
        P_value = ifelse(chi2_test$p.value < 0.0001, "< 0.0001",
                        sprintf("%.4f", chi2_test$p.value)),
        V_Cramer = round(v_cramer, 3)
      ))
    }
  }
}

print(round(cramer_matrix, 3))

# --- 5.2.4 Heatmap des associations (V de Cramér) ---

# Convertir en format long pour ggplot
cramer_df <- expand.grid(Var1 = cat_vars, Var2 = cat_vars)
cramer_df$Value <- as.vector(cramer_matrix)

# Créer la heatmap
p_heatmap <- ggplot(cramer_df, aes(x = Var1, y = Var2, fill = Value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Value, 3)), color = "black", size = 4) +
  scale_fill_gradient2(low = "white", high = "red", mid = "orange",
                       midpoint = 0.5, limit = c(0, 1),
                       name = "V de Cramér") +
  labs(title = "Heatmap des associations - V de Cramér",
       x = "", y = "") +
  coord_fixed()

print(p_heatmap)

# ggsave("outputs/figures/03_cramer_heatmap.pdf",
#        plot = p_heatmap, width = 8, height = 7)

# --- 5.2.5 Export des résultats des tests du Chi² ---

print(chi2_results)

# Export LaTeX
# chi2_export <- chi2_results[, c('Variable1', 'Variable2', 'P_value', 'V_Cramer')]
# xtab_chi2 <- xtable::xtable(chi2_export,
#                              label = "tab:chi2_tests")
# xtable::print.xtable(xtab_chi2,
#                      file = "outputs/tables/03_chi2_tests.tex",
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# --- 5.2.6 Tables de contingence pour toutes les paires ---

for (k in 1:nrow(chi2_results)) {
  var1 <- chi2_results$Variable1[k]
  var2 <- chi2_results$Variable2[k]
  v_val <- chi2_results$V_Cramer[k]

  # Créer la table de contingence
  cont_table <- table(df_cat[[var1]], df_cat[[var2]])

  # Convertir en pourcentages (% du total)
  cont_table_pct <- prop.table(cont_table) * 100

  # Ajouter les marges (totaux en %)
  cont_table_pct_margins <- addmargins(cont_table_pct)
  print(cont_table_pct_margins)

  # Export LaTeX
  # filename <- sprintf("outputs/tables/03_contingency_%s_%s.tex", var1, var2)
  # 
  # xtab_cont <- xtable::xtable(cont_table_pct_margins,
  #                              label = sprintf("tab:cont_%s_%s", var1, var2),
  #                              digits = 2)
  # xtable::print.xtable(xtab_cont,
  #                      file = filename,
  #                      booktabs = TRUE)

}

# ============================================================================
# 5.3 RELATIONS NUMÉRIQUES ↔ CATÉGORIQUES
# ============================================================================

# --- 5.3.1 ANOVA et Eta² pour toutes les combinaisons ---

# Initialiser le dataframe des résultats
anova_results <- data.frame(
  Var_Numerique = character(),
  Var_Categorique = character(),
  F_stat = numeric(),
  DDL_inter = integer(),
  DDL_intra = integer(),
  P_value = character(),
  Eta2 = numeric(),
  Interpretation = character(),
  stringsAsFactors = FALSE
)

# Boucle sur toutes les combinaisons
for (num_var in num_vars) {
  for (cat_var in cat_vars) {

    # Préparer les données avec variables nettoyées
    temp_df <- df[, c(paste0(num_var, "_clean"), paste0(cat_var, "_clean"))]
    colnames(temp_df) <- c(num_var, cat_var)
    temp_df <- temp_df[complete.cases(temp_df), ]

    # Convertir la variable catégorique en facteur
    temp_df[[cat_var]] <- as.factor(temp_df[[cat_var]])

    # ANOVA
    formula_anova <- as.formula(paste(num_var, "~", cat_var))
    anova_model <- aov(formula_anova, data = temp_df)
    anova_summary <- summary(anova_model)

    # Extraire statistiques
    f_stat <- anova_summary[[1]][["F value"]][1]
    p_value <- anova_summary[[1]][["Pr(>F)"]][1]
    ddl_inter <- anova_summary[[1]][["Df"]][1]
    ddl_intra <- anova_summary[[1]][["Df"]][2]

    # Calculer Eta²
    ss_inter <- anova_summary[[1]][["Sum Sq"]][1]
    ss_total <- sum(anova_summary[[1]][["Sum Sq"]])
    eta2 <- ss_inter / ss_total

    # Interprétation Eta²
    if (eta2 < 0.06) {
      interp <- "Faible"
    } else if (eta2 < 0.14) {
      interp <- "Modéré"
    } else {
      interp <- "Fort"
    }

    # Ajouter au dataframe
    anova_results <- rbind(anova_results, data.frame(
      Variable1 = num_var,
      Variable2 = cat_var,
      F_stat = round(f_stat, 2),
      DDL_inter = ddl_inter,
      DDL_intra = ddl_intra,
      P_value = ifelse(p_value < 0.0001, "< 0.0001", sprintf("%.4f", p_value)),
      Eta2 = round(eta2, 4),
      Interpretation = interp,
      stringsAsFactors = FALSE
    ))
  }
}

# Afficher les résultats (sans F_diff pour l'affichage)
print(anova_results)

# Export LaTeX (version simplifiée pour présentation)
# anova_export <- anova_results[, c("Variable1", "Variable2", "P_value", "Eta2")]
# xtab_anova <- xtable::xtable(anova_export,
#                              label = "tab:anova_eta2")
# xtable::print.xtable(xtab_anova,
#                      file = "outputs/tables/03_anova_eta2.tex",
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# --- 5.3.2 Heatmap des Eta² ---

# Créer matrice Eta²
eta2_matrix <- matrix(NA, nrow = length(num_vars), ncol = length(cat_vars),
                      dimnames = list(num_vars, cat_vars))

for (i in 1:nrow(anova_results)) {
  num_v <- anova_results$Variable1[i]
  cat_v <- anova_results$Variable2[i]
  eta2_matrix[num_v, cat_v] <- anova_results$Eta2[i]
}

# Convertir en format long pour ggplot
eta2_df <- expand.grid(Num_Var = num_vars, Cat_Var = cat_vars)
eta2_df$Eta2 <- as.vector(eta2_matrix)

# Créer la heatmap
p_eta2_heatmap <- ggplot(eta2_df, aes(x = Cat_Var, y = Num_Var, fill = Eta2)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Eta2, 3)), color = "black", size = 4) +
  scale_fill_gradient2(low = "white", high = "darkblue", mid = "lightblue",
                       midpoint = 0.10, limit = c(0, max(eta2_df$Eta2, na.rm = TRUE)),
                       name = expression(eta^2)) +
  labs(title = "Heatmap des associations - Eta²",
       x = "Variable Catégorique", y = "Variable Numérique") +
  coord_fixed(ratio = 1.5)

print(p_eta2_heatmap)

# ggsave("outputs/figures/03_eta2_heatmap.pdf",
#        plot = p_eta2_heatmap, width = 9, height = 8)

# --- 5.3.3 Boxplots groupés pour chaque combinaison ---

for (num_var in num_vars) {
  for (cat_var in cat_vars) {

    # Préparer les données avec variables nettoyées
    temp_df <- df[, c(paste0(num_var, "_clean"), paste0(cat_var, "_clean"))]
    colnames(temp_df) <- c(num_var, cat_var)
    temp_df <- temp_df[complete.cases(temp_df), ]
    temp_df[[cat_var]] <- as.factor(temp_df[[cat_var]])

    # Récupérer l'Eta² et la p-value correspondants
    row_idx <- which(anova_results$Variable1 == num_var &
                     anova_results$Variable2 == cat_var)
    eta2_val <- anova_results$Eta2[row_idx]
    p_val <- anova_results$P_value[row_idx]

    # Créer le boxplot
    p_box <- ggplot(temp_df, aes(x = .data[[cat_var]], y = .data[[num_var]], fill = .data[[cat_var]])) +
      geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
      labs(title = paste0(num_var, " selon ", cat_var),
           subtitle = sprintf("ANOVA: p-value = %s, eta² = %.4f", p_val, eta2_val),
           x = cat_var, y = num_var) +
      theme(legend.position = "none",
            axis.text.x = element_text(angle = 45, hjust = 1))
    print(p_box)
    # Sauvegarder
    # filename <- sprintf("outputs/figures/03_boxplot_%s_by_%s.pdf",
    #                     num_var, cat_var)
    # ggsave(filename, plot = p_box, width = 8, height = 6)
    # 
    # cat(sprintf("Boxplot généré : %s\n", filename))
  }
}

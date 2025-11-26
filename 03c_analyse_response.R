# ============================================================================
# 03c - ANALYSE DE LA VARIABLE RÉPONSE
# ============================================================================
# Contenu : Analyse de ClaimNb - Tests d'adéquation et choix de distribution
# ============================================================================

source("R/00_setup.R")

# ============================================================================
# 3.1 TEST D'ADÉQUATION : LOI DE POISSON
# ============================================================================

# --- 3.1.1 Distribution observée ---

# Fréquences observées
claimnb_freq <- table(df$ClaimNb)
n_total <- sum(claimnb_freq)

# --- 3.1.2 Estimation du paramètre lambda ---

lambdahat <- sum(df$ClaimNb) / sum(df$Exposure)

# --- 3.1.3 Probabilités théoriques sous H0: Poisson(λ̂) ---

k_values <- as.numeric(names(claimnb_freq))
k_max <- max(k_values)

# Calculer P(X=k) pour k=0,1,...,k_max-1
probs_poisson <- dpois(0:(k_max-1), lambda = lambdahat)

# Probabilité résiduelle P(X≥k_max)
prob_tail <- 1 - sum(probs_poisson)
probs_poisson <- c(probs_poisson, prob_tail)

# --- 3.1.4 Test du Chi² ---

# Fréquences théoriques
freq_theoriques <- n_total * probs_poisson

# Statistique du Chi²
chi2_stat <- sum((claimnb_freq - freq_theoriques)^2 / freq_theoriques)

# Degrés de liberté : k - 1 - 1 (1 paramètre estimé)
ddl <- length(claimnb_freq) - 2

# P-value
pval <- 1 - pchisq(chi2_stat, df = ddl)

# --- 3.1.4.1 Vérification des conditions de validité ---

# Condition 1 : n ≥ 30
cond1 <- n_total >= 30

# Condition 2 : np_i ≥ 1 pour tout i
cond2 <- all(freq_theoriques >= 1)

# Condition 3 : np_i ≥ 5 pour 80% des i au moins
cond3 <- sum(freq_theoriques >= 5) / length(freq_theoriques) >= 0.80

cat(sprintf("Condition 1 (n ≥ 30) : %s (n = %d)\n",
            ifelse(cond1, "✓ Vérifiée", "✗ Non vérifiée"), n_total))
cat(sprintf("Condition 2 (np_i ≥ 1 pour tout i) : %s (min(np_i) = %.2f)\n",
            ifelse(cond2, "✓ Vérifiée", "✗ Non vérifiée"), min(freq_theoriques)))
cat(sprintf("Condition 3 (np_i ≥ 5 pour 80%% des i) : %s (%.1f%% des catégories)\n",
            ifelse(cond3, "✓ Vérifiée", "✗ Non vérifiée"),
            100 * sum(freq_theoriques >= 5) / length(freq_theoriques)))

cat(sprintf("H0 : ClaimNb ~ Poisson(λ = %.4f)\n", lambdahat))
cat(sprintf("Statistique Chi² : %.2f\n", chi2_stat))
cat(sprintf("Degrés de liberté : %d\n", ddl))
cat(sprintf("P-value : %.4f\n", pval))

# --- 3.1.5 Table de comparaison détaillée : Observé vs Poisson ---

# Créer dataframe de comparaison avec toutes les statistiques
comparison_df <- data.frame(
  Nombre_sinistres = 0:k_max,
  Frequence_obs = as.numeric(claimnb_freq),
  Freq_relative_obs = round(as.numeric(claimnb_freq) / n_total, 4),
  Prob_Poisson = round(probs_poisson, 4),
  Freq_theorique = round(freq_theoriques, 2)
)

print(head(comparison_df, 15))

# Export LaTeX (15 premières lignes)
# xtab_comparison <- xtable::xtable(head(comparison_df, 15),
#                                    label = "tab:comparison_poisson",
#                                    digits = c(0, 0, 0, 4, 4, 2))
# xtable::print.xtable(xtab_comparison,
#                      file = "outputs/tables/03_comparison_poisson.tex",
#                      include.rownames = FALSE,
#                      booktabs = TRUE)

# --- 3.1.6 Visualisation : Fréquences relatives observées vs prédites ---

# Format long pour ggplot
comparison_long <- comparison_df %>%
  tidyr::pivot_longer(cols = c(Freq_relative_obs, Prob_Poisson),
                      names_to = "Type",
                      values_to = "Probabilite") %>%
  mutate(Type = ifelse(Type == "Freq_relative_obs", "Observé", "Poisson théorique"))

# Graphique de comparaison
p_comparison <- ggplot(comparison_long, aes(x = Nombre_sinistres, y = Probabilite, fill = Type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.7) +
  scale_fill_manual(values = c("Observé" = "#0072B2", "Poisson théorique" = "#D55E00")) +
  labs(title = "Test d'adéquation : Observé vs Poisson",
       x = "Nombre de sinistres",
       y = "Fréquence relative / Probabilité",
       fill = "Distribution") +
  scale_x_continuous(breaks = 0:k_max) +
  theme(legend.position = "bottom")
print(p_comparison)

# ggsave("outputs/figures/03_adequation_poisson.pdf",
#        plot = p_comparison, width = 10, height = 6)

# ============================================================================
# 3.2 GRAPHE SKEWNESS-KURTOSIS (CULLEN & FREY)
# ============================================================================

# Ouvrir le device PDF pour sauvegarder le graphique
# pdf("outputs/figures/03_cullen_frey.pdf", width = 8, height = 6)

# Générer le graphe de Cullen-Frey avec bootstrap
fitdistrplus::descdist(df$ClaimNb, discrete = TRUE, boot = 1000)

# Fermer le device
# dev.off()

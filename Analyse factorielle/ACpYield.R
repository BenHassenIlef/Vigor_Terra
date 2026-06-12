# ══════════════════════════════════════════════════════════════
#   ACP — YIELD_PREDICTION.R
#   But : Explorer les variables qui influencent
#         le rendement agricole (T/ha)
# ══════════════════════════════════════════════════════════════

library(FactoMineR)
library(factoextra)
library(tidyverse)
library(corrplot)

# ─────────────────────────────────────────────
# 1. CHARGER LES DONNÉES
# ─────────────────────────────────────────────
df <- read.csv("C:\\Users\\benha\\Desktop\\VigorTerra-master\\DATA\\dataset_filtré.csv", stringsAsFactors = FALSE)
df <- df %>% filter(!is.na(rendement_tonnes_ha))

# Feature engineering
df <- df %>%
  mutate(
    NP_ratio    = azote_N / (phosphore_P_mg_kg + 1e-5),
    NK_ratio    = azote_N / (potassium_K_mg_kg  + 1e-5),
    NPK_total   = azote_N + phosphore_P_mg_kg + potassium_K_mg_kg,
    temp_x_rain = temperature_moyenne_c * pluviometrie_mm,
    log_surface = log1p(surface_cultivee_ha)
  )

cat("═══════════════════════════════════════════\n")
cat("   🌾 ACP — YIELD PREDICTION\n")
cat("═══════════════════════════════════════════\n")
cat(sprintf("  Lignes : %d\n", nrow(df)))

# ─────────────────────────────────────────────
# 2. VARIABLES POUR L'ACP
# ─────────────────────────────────────────────
vars_acp <- c(
  "surface_cultivee_ha", "log_surface",
  "pluviometrie_mm", "temperature_moyenne_c",
  "humidite_pct", "ph",
  "azote_N", "phosphore_P_mg_kg", "potassium_K_mg_kg",
  "NP_ratio", "NK_ratio", "NPK_total", "temp_x_rain"
)

df_acp <- df %>%
  select(all_of(vars_acp)) %>%
  na.omit()

cat(sprintf("  Dataset ACP : %d × %d\n", nrow(df_acp), ncol(df_acp)))

# ─────────────────────────────────────────────
# 3. MATRICE DE CORRÉLATION
# ─────────────────────────────────────────────
mat_cor <- cor(df_acp, use="complete.obs")

png("yield_correlation.png", width=900, height=800)
corrplot(mat_cor,
         method="color", type="upper",
         tl.cex=0.8, addCoef.col="black",
         number.cex=0.6,
         title="Corrélations — Yield Prediction",
         mar=c(0,0,2,0))
dev.off()


# ─────────────────────────────────────────────
# 4. CALCUL ACP
# ─────────────────────────────────────────────
acp      <- PCA(df_acp, scale.unit=TRUE, graph=FALSE)
eigenval <- acp$eig

cat("\n  📊 Variance expliquée :\n")
cat(sprintf("  %-6s %-12s %-12s\n","Axe","Variance%","Cumulée%"))
cat("  ", paste(rep("─",32), collapse=""), "\n")
for (i in 1:nrow(eigenval)) {
  marker <- ifelse(eigenval[i,3] <= 91 &
                     (i==1 || eigenval[i-1,3] < 91), " ✅","")
  cat(sprintf("  ACP%-3d %-12.2f%% %-12.2f%%%s\n",
              i, eigenval[i,2], eigenval[i,3], marker))
}
# Résultats réels :
# ACP1=34.45% | ACP2=24.94% | 4 axes=82.74%
n_80 <- which(eigenval[,3] >= 80)[1]
n_85 <- which(eigenval[,3] >= 85)[1]
cat(sprintf("\n  → %d axes → 80%% variance\n", n_80))
cat(sprintf("  → %d axes → 85%% variance\n", n_85))

# ─────────────────────────────────────────────
# 5. SCREE PLOT
# ─────────────────────────────────────────────
png("yield_acp_scree.png", width=800, height=500)
fviz_eig(acp,
         addlabels=TRUE, ylim=c(0,40),
         barfill="darkorange", barcolor="darkorange",
         linecolor="red",
         main="Scree Plot — Yield Prediction ACP",
         xlab="Composantes", ylab="% Variance") +
  geom_hline(yintercept=7.7, linetype="dashed",
             color="blue", linewidth=0.8) +
  theme_minimal()
dev.off()


# ─────────────────────────────────────────────
# 6. CERCLE DE CORRÉLATION
# ─────────────────────────────────────────────
png("yield_acp_cercle.png", width=900, height=800)
fviz_pca_var(acp,
             axes=c(1,2),
             col.var="contrib",
             gradient.cols=c("blue","yellow","red"),
             repel=TRUE,
             title="Cercle de Corrélation — Yield Prediction\n(couleur = contribution)") +
  theme_minimal()
dev.off()
cat("  💾 yield_acp_cercle.png\n")

# ─────────────────────────────────────────────
# 7. INDIVIDUS colorés par rendement
# ─────────────────────────────────────────────
# Récupérer rendement pour les lignes complètes
idx_complet  <- which(complete.cases(df[vars_acp]))
rend_complet <- df$rendement_tonnes_ha[idx_complet]

png("yield_acp_individus.png", width=900, height=700)
fviz_pca_ind(acp,
             axes=c(1,2),
             geom.ind="point",
             pointsize=1.5,
             alpha.ind=0.6,
             col.ind=rend_complet,
             gradient.cols=c("red","yellow","green"),
             title="Individus — Yield Prediction\n(couleur = rendement T/ha)",
             legend.title="Rendement\n(T/ha)") +
  theme_minimal()
dev.off()

# ─────────────────────────────────────────────
# 8. BIPLOT
# ─────────────────────────────────────────────
png("yield_acp_biplot.png", width=900, height=800)
fviz_pca_biplot(acp,
                axes=c(1,2),
                geom.ind="point",
                pointsize=1,
                alpha.ind=0.4,
                col.ind="grey50",
                col.var="red",
                repel=TRUE,
                title="Biplot — Yield Prediction (ACP1 × ACP2)") +
  theme_minimal()
dev.off()

# ─────────────────────────────────────────────
# 9. CONTRIBUTIONS
# ─────────────────────────────────────────────
png("yield_contrib_acp1.png", width=800, height=500)
fviz_contrib(acp, choice="var", axes=1, top=13,
             title="Contributions — ACP1 (34.45%)",
             fill="darkorange", color="darkorange") +
  theme_minimal()
dev.off()

png("yield_contrib_acp2.png", width=800, height=500)
fviz_contrib(acp, choice="var", axes=2, top=13,
             title="Contributions — ACP2 (24.94%)",
             fill="steelblue", color="steelblue") +
  theme_minimal()
dev.off()


# ─────────────────────────────────────────────
# 10. INTERPRÉTATION
# ─────────────────────────────────────────────
cat("\n═══════════════════════════════════════════\n")
cat("   ✅ INTERPRÉTATION YIELD PREDICTION ACP\n")
cat("═══════════════════════════════════════════\n")
cat("  ACP1 (34.45%) → axe CLIMATIQUE + SOL\n")
cat("    → phosphore (20%) + NP_ratio (16%)\n")
cat("    + pluie (12%) + temp×pluie (11%)\n")
cat("  ACP2 (24.94%) → axe FERTILISANTS\n")
cat("    → NPK_total (26%) + potassium (23%)\n")
cat("    + azote (15%)\n")
cat("  4 axes → 82.74% variance ✅\n")
cat("\n  🔗 LIEN AVEC PYTHON (RF Feature Importance) :\n")
cat("  ACP1 → variables climatiques importantes\n")
cat("  RF   → crop_encoded domine (65%)\n")
cat("       → le type de culture absorbe\n")
cat("         l'effet climatique de l'ACP ✅\n")
cat("═══════════════════════════════════════════\n")


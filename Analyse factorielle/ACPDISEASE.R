# ══════════════════════════════════════════════════════════════
#   ACP — DISEASE_RISK.R
#   Analyse en Composantes Principales
#   Dataset : dataset_filtré.csv
#   But     : Explorer les variables qui séparent
#             Sain (0) et À risque (1)
# ══════════════════════════════════════════════════════════════

# ─────────────────────────────────────────────
# 0. PACKAGES
# ─────────────────────────────────────────────
# install.packages(c("FactoMineR","factoextra","tidyverse","corrplot"))
library(FactoMineR)
library(factoextra)
library(tidyverse)
library(corrplot)

# ─────────────────────────────────────────────
# 1. CHARGER LES DONNÉES
# ─────────────────────────────────────────────
df <- read.csv("dataset_filtré.csv", stringsAsFactors = FALSE)
df <- df %>% filter(!is.na(rendement_tonnes_ha))

cat("═══════════════════════════════════════════\n")
cat("   🦠 ACP — DISEASE RISK\n")
cat("═══════════════════════════════════════════\n")
cat(sprintf("  Lignes : %d | Colonnes : %d\n", nrow(df), ncol(df)))

# ─────────────────────────────────────────────
# 2. CRÉER LA CIBLE disease_risk
# ─────────────────────────────────────────────
# Z-score du rendement par culture
df <- df %>%
  group_by(Item) %>%
  mutate(
    crop_mean    = mean(rendement_tonnes_ha, na.rm=TRUE),
    crop_std     = sd(rendement_tonnes_ha,   na.rm=TRUE),
    crop_std     = ifelse(is.na(crop_std) | crop_std==0, 0.1, crop_std),
    yield_zscore = (rendement_tonnes_ha - crop_mean) / (crop_std + 1e-5)
  ) %>%
  ungroup()

# Seuils 70e percentile
hum_q70  <- quantile(df$humidite_pct,          0.70, na.rm=TRUE)
temp_q70 <- quantile(df$temperature_moyenne_c,  0.70, na.rm=TRUE)
rain_q70 <- quantile(df$pluviometrie_mm,         0.70, na.rm=TRUE)

# Conditions de risque
df <- df %>%
  mutate(
    cond_fungal    = humidite_pct > hum_q70 & temperature_moyenne_c > temp_q70,
    cond_root_rot  = humidite_pct > hum_q70 & pluviometrie_mm > rain_q70,
    cond_low_yield = yield_zscore < -0.5,
    disease_risk   = as.integer(cond_fungal | cond_root_rot | cond_low_yield)
  )

cat(sprintf("  Sains    (0) : %d\n", sum(df$disease_risk == 0, na.rm=TRUE)))
cat(sprintf("  À risque (1) : %d\n", sum(df$disease_risk == 1, na.rm=TRUE)))

# ─────────────────────────────────────────────
# 3. VARIABLES POUR L'ACP
# ─────────────────────────────────────────────
vars_acp <- c(
  "surface_cultivee_ha",
  "pluviometrie_mm",
  "temperature_moyenne_c",
  "humidite_pct",
  "ph",
  "azote_N",
  "phosphore_P_mg_kg",
  "potassium_K_mg_kg",
  "rendement_tonnes_ha"
)

df_acp <- df %>%
  select(all_of(vars_acp)) %>%
  na.omit()

cat(sprintf("\n  Dataset ACP : %d × %d\n", nrow(df_acp), ncol(df_acp)))

# ─────────────────────────────────────────────
# 4. MATRICE DE CORRÉLATION
# ─────────────────────────────────────────────
mat_cor <- cor(df_acp, use="complete.obs")

png("disease_correlation.png", width=800, height=700)
corrplot(mat_cor,
         method      = "color",
         type        = "upper",
         tl.cex      = 0.9,
         addCoef.col = "black",
         number.cex  = 0.7,
         title       = "Corrélations — Disease Risk",
         mar         = c(0,0,2,0))
dev.off()
cat("  💾 disease_correlation.png\n")

# ─────────────────────────────────────────────
# 5. CALCUL ACP
# ─────────────────────────────────────────────
acp      <- PCA(df_acp, scale.unit=TRUE, graph=FALSE)
eigenval <- acp$eig

cat("\n  📊 Variance expliquée :\n")
cat(sprintf("  %-6s %-14s %-12s %-12s\n",
            "Axe","Val. propre","Variance%","Cumulée%"))
cat("  ", paste(rep("─",46), collapse=""), "\n")
for (i in 1:nrow(eigenval)) {
  marker <- ifelse(eigenval[i,3] <= 89 &
                     (i==1 || eigenval[i-1,3] < 89), " ✅", "")
  cat(sprintf("  ACP%-3d %-14.4f %-12.2f%% %-12.2f%%%s\n",
              i, eigenval[i,1], eigenval[i,2], eigenval[i,3], marker))
}

# Résultats réels :
# ACP1 = 37.17% | ACP2 = 21.91% | 4 axes = 81.34%
n_80 <- which(eigenval[,3] >= 80)[1]
n_85 <- which(eigenval[,3] >= 85)[1]
cat(sprintf("\n  → %d axes → 80%% variance\n", n_80))
cat(sprintf("  → %d axes → 85%% variance\n", n_85))

# ─────────────────────────────────────────────
# 6. SCREE PLOT
# ─────────────────────────────────────────────
png("disease_acp_scree.png", width=800, height=500)
fviz_eig(acp,
         addlabels  = TRUE,
         ylim       = c(0, 45),
         barfill    = "steelblue",
         barcolor   = "steelblue",
         linecolor  = "red",
         main       = "Scree Plot — Disease Risk ACP",
         xlab       = "Composantes",
         ylab       = "% Variance") +
  geom_hline(yintercept=10, linetype="dashed",
             color="orange", linewidth=0.8) +
  theme_minimal()
dev.off()
cat("  💾 disease_acp_scree.png\n")

# ─────────────────────────────────────────────
# 7. CERCLE DE CORRÉLATION
# ─────────────────────────────────────────────
png("disease_acp_cercle.png", width=800, height=700)
fviz_pca_var(acp,
             axes         = c(1,2),
             col.var      = "contrib",
             gradient.cols= c("blue","yellow","red"),
             repel        = TRUE,
             title        = "Cercle de Corrélation — Disease Risk\n(couleur = contribution)") +
  theme_minimal()
dev.off()
cat("  💾 disease_acp_cercle.png\n")

# ─────────────────────────────────────────────
# 8. INDIVIDUS colorés par disease_risk
# ─────────────────────────────────────────────
# Récupérer les indices des lignes sans NA
idx_complet <- which(complete.cases(df[vars_acp]))
risk_color  <- factor(df$disease_risk[idx_complet],
                      labels=c("Sain (0)","À risque (1)"))

png("disease_acp_individus.png", width=800, height=700)
fviz_pca_ind(acp,
             axes      = c(1,2),
             geom.ind  = "point",
             pointsize = 1.5,
             alpha.ind = 0.6,
             col.ind   = risk_color,
             palette   = c("green","red"),
             addEllipses = TRUE,
             title     = "Individus — Disease Risk\n(vert=Sain | rouge=À risque)",
             legend.title = "Statut") +
  theme_minimal()
dev.off()
cat("  💾 disease_acp_individus.png\n")

# ─────────────────────────────────────────────
# 9. CONTRIBUTIONS
# ─────────────────────────────────────────────
png("disease_contrib_acp1.png", width=800, height=500)
fviz_contrib(acp, choice="var", axes=1, top=9,
             title="Contributions — ACP1 (37.17%)",
             fill="steelblue", color="steelblue") +
  theme_minimal()
dev.off()

png("disease_contrib_acp2.png", width=800, height=500)
fviz_contrib(acp, choice="var", axes=2, top=9,
             title="Contributions — ACP2 (21.91%)",
             fill="tomato", color="tomato") +
  theme_minimal()
dev.off()
cat("  💾 disease_contrib_acp1.png\n")
cat("  💾 disease_contrib_acp2.png\n")

# ─────────────────────────────────────────────
# 10. INTERPRÉTATION
# ─────────────────────────────────────────────
cat("\n═══════════════════════════════════════════\n")
cat("   ✅ INTERPRÉTATION DISEASE RISK ACP\n")
cat("═══════════════════════════════════════════\n")
cat("  ACP1 (37.17%) → axe CLIMATIQUE + SOL\n")
cat("    → phosphore (23.5%) + temp (20.8%) + ph (19.5%)\n")
cat("    → humidite  (16.7%) + pluie (16.5%)\n")
cat("  ACP2 (21.91%) → axe FERTILISANTS\n")
cat("    → potassium (40.3%) + azote (39.6%)\n")
cat("  4 axes → 81.34% variance ✅\n")
cat("  Lien Python : ces variables sont dans\n")
cat("  FEATURES de Disease_Risk.ipynb ✅\n")
cat("═══════════════════════════════════════════\n")
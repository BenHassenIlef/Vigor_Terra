# ══════════════════════════════════════════════════════════════
#   ACP — PRODUCTIVITY_CLASSIFICATION.R
#   Affichage dans RStudio Plot (pas de fichiers PNG)
# ══════════════════════════════════════════════════════════════

library(FactoMineR)
library(factoextra)
library(tidyverse)
library(corrplot)

# ── 1. DONNÉES ────────────────────────────────────────────────
df <- read.csv("C:\\Users\\benha\\Desktop\\VigorTerra-master\\DATA\\dataset_filtré.csv", stringsAsFactors = FALSE)
df <- df %>% filter(!is.na(rendement_tonnes_ha))

df <- df %>%
  mutate(NPK_total = azote_N + phosphore_P_mg_kg + potassium_K_mg_kg)

# ── 2. K-MEANS k=3 ───────────────────────────────────────────
vars_cluster <- c("ph","azote_N","phosphore_P_mg_kg",
                  "potassium_K_mg_kg","NPK_total",
                  "pluviometrie_mm","temperature_moyenne_c",
                  "humidite_pct","rendement_tonnes_ha")

df_cls <- df %>% select(all_of(vars_cluster)) %>% na.omit()

minmax <- function(x) (x - min(x)) / (max(x) - min(x))
df_cls_scaled <- as.data.frame(lapply(df_cls, minmax))

set.seed(42)
km <- kmeans(df_cls_scaled, centers = 3, nstart = 10)
df_cls$cluster <- km$cluster

cluster_means <- tapply(df_cls$rendement_tonnes_ha, df_cls$cluster, mean)
rank_clusters <- rank(cluster_means)
label_map <- c("Low Productivity", "Medium Productivity", "High Productivity")
df_cls$productivity_label <- label_map[rank_clusters[df_cls$cluster]]

# ── 3. VARIABLES ACP ──────────────────────────────────────────
vars_acp <- c("ph","azote_N","phosphore_P_mg_kg",
              "potassium_K_mg_kg","NPK_total",
              "pluviometrie_mm","temperature_moyenne_c",
              "humidite_pct","rendement_tonnes_ha")

df_acp <- df_cls[vars_acp]

# ── 4. MATRICE DE CORRÉLATION ─────────────────────────────────
mat_cor <- cor(df_acp, use = "complete.obs")

windows()
corrplot(mat_cor,
         method      = "color",
         type        = "upper",
         tl.cex      = 0.9,
         addCoef.col = "black",
         number.cex  = 0.7,
         title       = "Corrélations — Productivity",
         mar         = c(0, 0, 2, 0))

# ── 5. CALCUL ACP ─────────────────────────────────────────────
acp <- PCA(df_acp, scale.unit = TRUE, graph = FALSE)

# ── 6. SCREE PLOT ─────────────────────────────────────────────
windows()
print(
  fviz_eig(acp,
           addlabels = TRUE,
           ylim      = c(0, 45),
           barfill   = "forestgreen",
           barcolor  = "forestgreen",
           linecolor = "red",
           main      = "Scree Plot — Productivity ACP",
           xlab      = "Composantes",
           ylab      = "% Variance") +
    geom_hline(yintercept = 11.1, linetype = "dashed",
               color = "orange", linewidth = 0.8) +
    theme_minimal()
)

# ── 7. CERCLE DE CORRÉLATION ──────────────────────────────────
windows()
print(
  fviz_pca_var(acp,
               axes          = c(1, 2),
               col.var       = "contrib",
               gradient.cols = c("blue", "yellow", "red"),
               repel         = TRUE,
               title         = "Cercle de Corrélation — Productivity\n(couleur = contribution)") +
    theme_minimal()
)

# ── 8. INDIVIDUS colorés par cluster ─────────────────────────
prod_color <- factor(df_cls$productivity_label,
                     levels = c("Low Productivity",
                                "Medium Productivity",
                                "High Productivity"))

windows()
print(
  fviz_pca_ind(acp,
               axes         = c(1, 2),
               geom.ind     = "point",
               pointsize    = 2,
               alpha.ind    = 0.7,
               col.ind      = prod_color,
               palette      = c("red", "orange", "green"),
               addEllipses  = TRUE,
               ellipse.type = "confidence",
               title        = "Individus — Productivity Clusters\n(K-Means k=3 confirmé par ACP)",
               legend.title = "Productivité") +
    theme_minimal()
)

# ── 9. CONTRIBUTIONS ──────────────────────────────────────────
windows()
print(
  fviz_contrib(acp, choice = "var", axes = 1, top = 9,
               title = "Contributions — ACP1 (37.18%)",
               fill  = "forestgreen", color = "forestgreen") +
    theme_minimal()
)

windows()
print(
  fviz_contrib(acp, choice = "var", axes = 2, top = 9,
               title = "Contributions — ACP2 (31.48%)",
               fill  = "darkorange", color = "darkorange") +
    theme_minimal()
)
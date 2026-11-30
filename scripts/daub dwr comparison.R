
#Inventory & Monitoring final project
#Comparison of dry weight rank and daubenmire methods
#Are these two methods comparable? How are they different?

# Load required packages

library(tidyverse)
library(readxl)
library(vegan)

# 1. Load the original data ----------------------------------------------------
dwr_raw <- read_csv("data_raw/DryWeightRank_StateTransition_VGS.csv")
daub_raw <- read_excel("data_raw/Daubenmire_StateTransition_VGS.xlsx", 
                       sheet = "Cover frequency (by quadrat)")

# 2. Filter for SiteID = LUSLU_5 (case-insensitive) ----------------------------
dwr_5 <- dwr_raw %>%
  filter(toupper(SiteID) == "LUSLU_5")

daub_5 <- daub_raw %>%
  filter(toupper(SiteID) == "LUSLU_5")

# 3. Calculate DWR Composition (%) using standard 70 / 21 / 9 multipliers ------
n_quadrats_dwr <- dwr_5 %>%
  distinct(Transect, SampleNumber) %>%
  nrow()

dwr_comp <- dwr_5 %>%
  mutate(weight = case_when(
    nValue == 1 ~ 70,
    nValue == 2 ~ 21,
    nValue == 3 ~ 9,
    TRUE ~ 0
  )) %>%
  group_by(SpeciesSymbol) %>%
  summarise(DWR_Pct = sum(weight, na.rm = TRUE) / n_quadrats_dwr, .groups = "drop")

# 4. Calculate Daubenmire Relative Cover (%) -----------------------------------
n_quadrats_daub <- daub_5 %>%
  distinct(Transect, SampleNumber) %>%
  nrow()

daub_comp <- daub_5 %>%
  group_by(SpeciesSymbol) %>%
  summarise(
    Daub_Sum = sum(nValue, na.rm = TRUE),
    Daub_AbsCover_Pct = Daub_Sum / n_quadrats_daub,
    .groups = "drop"
  ) %>%
  mutate(Daub_RelCover_Pct = (Daub_Sum / sum(Daub_Sum)) * 100) %>%
  select(SpeciesSymbol, Daub_RelCover_Pct, Daub_AbsCover_Pct)

# 5. Combine both methods into a single comparison table -----------------------
comp_df <- full_join(dwr_comp, daub_comp, by = "SpeciesSymbol") %>%
  replace_na(list(DWR_Pct = 0, Daub_RelCover_Pct = 0, Daub_AbsCover_Pct = 0)) %>%
  mutate(Diff_DWR_minus_Daub = DWR_Pct - Daub_RelCover_Pct) %>%
  arrange(desc(DWR_Pct))

print(comp_df, n = Inf)

# 6. Statistical Comparison ----------------------------------------------------
# Pearson & Spearman correlations
pearson_res  <- cor.test(comp_df$DWR_Pct, comp_df$Daub_RelCover_Pct, method = "pearson")
spearman_res <- cor.test(comp_df$DWR_Pct, comp_df$Daub_RelCover_Pct, method = "spearman")

# Paired non-parametric test (Wilcoxon signed-rank)
wilcox_res <- wilcox.test(comp_df$DWR_Pct, comp_df$Daub_RelCover_Pct, paired = TRUE)

# Bray-Curtis Dissimilarity & Similarity (using vegan)
comp_matrix <- rbind(
  DWR  = comp_df$DWR_Pct,
  Daub = comp_df$Daub_RelCover_Pct
)
bc_dissim <- as.numeric(vegdist(comp_matrix, method = "bray"))
bc_sim    <- (1 - bc_dissim) * 100

# MAE & RMSE
mae  <- mean(abs(comp_df$Diff_DWR_minus_Daub))
rmse <- sqrt(mean(comp_df$Diff_DWR_minus_Daub^2))

# Print summary metrics
cat("\n--- Comparability Summary (LUSLU_5) ---\n")
cat(sprintf("Pearson r:                %.4f (p = %.4e)\n", pearson_res$estimate, pearson_res$p.value))
cat(sprintf("Spearman rho:             %.4f (p = %.4e)\n", spearman_res$estimate, spearman_res$p.value))
cat(sprintf("Wilcoxon signed-rank p:   %.4f\n", wilcox_res$p.value))
cat(sprintf("Bray-Curtis Similarity:   %.2f%% (Dissimilarity = %.4f)\n", bc_sim, bc_dissim))
cat(sprintf("MAE:                      %.2f%%\n", mae))
cat(sprintf("RMSE:                     %.2f%%\n", rmse))

# 7. Visualizations ------------------------------------------------------------
# Plot A: 1:1 Agreement Scatter Plot
ggplot(comp_df, aes(x = Daub_RelCover_Pct, 
                    y = DWR_Pct, 
                    color = reorder(SpeciesSymbol, -DWR_Pct))) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 3.5, alpha = 0.9) +
  coord_equal(xlim = c(0, 40), ylim = c(0, 40)) +
  scale_color_brewer(palette = "Paired", name = "Species") +
  labs(
    title = "DWR vs. Daubenmire Relative Cover (LUSLU_5)",
    subtitle = sprintf("Pearson r = %.3f | Bray-Curtis Similarity = %.1f%%", 
                       pearson_res$estimate, bc_sim),
    x = "Daubenmire Relative Cover (%)",
    y = "Dry Weight Rank Composition (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

# Plot B: Side-by-Side Bar Chart by Species
comp_long <- comp_df %>%
  select(SpeciesSymbol, DWR_Pct, Daub_RelCover_Pct) %>%
  pivot_longer(cols = c(DWR_Pct, Daub_RelCover_Pct),
               names_to = "Method", values_to = "Percent") %>%
  mutate(Method = recode(Method,
                         DWR_Pct = "Dry Weight Rank (%)",
                         Daub_RelCover_Pct = "Daubenmire Rel. Cover (%)"))

ggplot(comp_long, aes(x = reorder(SpeciesSymbol, -Percent), y = Percent, fill = Method)) +
  geom_col(position = "dodge") +
  labs(
    title = "Species Composition Comparison: LUSLU_5",
    x = "Species Symbol",
    y = "Relative Composition (%)",
    fill = "Method"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(knitr)

metrics_table <- tibble(
  Metric = c(
    "Pearson's r",
    "Spearman's rho",
    "Bray-Curtis Similarity (%)",
    "Bray-Curtis Dissimilarity",
    "Wilcoxon Signed-Rank (W)",
    "Mean Absolute Error (MAE %)",
    "Root Mean Square Error (RMSE %)"
  ),
  Value = c(
    round(pearson_res$estimate, 4),
    round(spearman_res$estimate, 4),
    round(bc_sim, 2),
    round(bc_dissim, 4),
    as.numeric(wilcox_res$statistic),
    round(mae, 2),
    round(rmse, 2)
  ),
  p_value = c(
    formatC(pearson_res$p.value, format = "e", digits = 2),
    formatC(spearman_res$p.value, format = "e", digits = 2),
    "—",
    "—",
    round(wilcox_res$p.value, 4),
    "—",
    "—"
  )
)

kable(metrics_table, col.names = c("Metric", "Value", "p-value"))

library(gridExtra)

png("metrics_table.png", width = 1800, height = 800, res = 300)
grid.table(metrics_table, rows = NULL)
dev.off()
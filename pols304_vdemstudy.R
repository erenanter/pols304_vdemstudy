# ==============================================================================
# POLS304 - DEVELOPMENT OF CONTEMPORARY DEMOCRACIES
# AUTHOR: Eren Anter
# DATE: 21.03.2026
# DESCRIPTION: Operationalizing Democracy in Germany (V-Dem Analysis)
# ==============================================================================

# --- 0. SETUP & GLOBAL VARIABLES ---
library(vdemdata)
library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
library(ggrepel)

# IMF - Advanced Economies (AE)
imf_advanced <- c("Australia", "Austria", "Belgium", "Canada", "Croatia", "Cyprus", 
                  "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", 
                  "Greece", "Hong Kong", "Iceland", "Ireland", "Israel", "Italy", 
                  "Japan", "Latvia", "Lithuania", "Luxembourg", "Malta", "Netherlands", 
                  "New Zealand", "Norway", "Portugal", "Singapore", "Slovakia", 
                  "Slovenia", "South Korea", "Spain", "Sweden", "Switzerland", 
                  "Taiwan", "United Kingdom", "United States of America")

# IMF - Low-Income Developing Countries (LIDC)
imf_lidc <- c("Afghanistan", "Bangladesh", "Benin", "Bhutan", "Burkina Faso", "Burundi", 
              "Cambodia", "Cameroon", "Central African Republic", "Chad", "Comoros", 
              "Democratic Republic of the Congo", "Djibouti", "East Timor", "Eritrea", 
              "Ethiopia", "Ghana", "Guinea", "Guinea-Bissau", "Haiti", "Honduras", 
              "Ivory Coast", "Kenya", "Kiribati", "Kyrgyzstan", "Laos", "Lesotho", 
              "Liberia", "Madagascar", "Malawi", "Mali", "Mauritania", "Moldova", 
              "Mozambique", "Burma/Myanmar", "Nepal", "Nicaragua", "Niger", "Nigeria", 
              "Papua New Guinea", "Republic of the Congo", "Rwanda", "Sao Tome and Principe", 
              "Senegal", "Sierra Leone", "Solomon Islands", "Somalia", "South Sudan", 
              "Sudan", "Syria", "Tajikistan", "Tanzania", "The Gambia", "Togo", "Uganda", 
              "Uzbekistan", "Yemen", "Zambia", "Zimbabwe")

# Ortak Renk Paleti
custom_colors <- c(
  "Germany"   = "#D71920", 
  "Developed" = "#11324F", 
  "Emerging"  = "#0096A6", 
  "LIDC"      = "#828A95"  
)

# ==============================================================================
# PART 1: PROCEDURAL DEFINITION OF DEMOCRACY
# ==============================================================================

# 1.1 Veri Haz??rl?????? ve Hesaplama
calculate_procedural <- function(data, category_name) {
  data %>%
    group_by(year) %>%
    summarise(
      n_sample = n(),
      v2mebias = mean(v2mebias, na.rm = TRUE),
      v2psbars = mean(v2psbars, na.rm = TRUE),
      v2elrgstry = mean(v2elrgstry, na.rm = TRUE),
      v2elirreg = mean(v2elirreg, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(Category = category_name) %>%
    select(Category, year, n_sample, everything())
}

dev_avg_proc <- vdem %>% filter(country_name %in% imf_advanced & year >= 2006 & year <= 2025) %>% calculate_procedural("Developed")
lidc_avg_proc <- vdem %>% filter(country_name %in% imf_lidc & year >= 2006 & year <= 2025) %>% calculate_procedural("LIDC")
emg_avg_proc <- vdem %>% filter(!country_name %in% c(imf_advanced, imf_lidc, "Germany") & year >= 2006 & year <= 2025) %>% calculate_procedural("Emerging")
germany_proc <- vdem %>% filter(country_name == "Germany" & year >= 2006 & year <= 2025) %>% calculate_procedural("Germany")

final_procedural <- bind_rows(germany_proc, dev_avg_proc, emg_avg_proc, lidc_avg_proc)
write_excel_csv2(final_procedural, "vdem_procedural_comparative.csv")

# 1.2 G??rselle??tirme Manip??lasyonu
df_proc_long <- final_procedural %>%
  select(-n_sample) %>% 
  pivot_longer(cols = starts_with("v2"), names_to = "Indicator", values_to = "Score") %>%
  mutate(
    Indicator = case_when(
      Indicator == "v2mebias" ~ "1. Media Bias",
      Indicator == "v2psbars" ~ "2. Barriers to Parties",
      Indicator == "v2elrgstry" ~ "3. Voter Registry Quality",
      Indicator == "v2elirreg" ~ "4. Voting Irregularities"
    ),
    Category = factor(Category, levels = c("Germany", "Developed", "Emerging", "LIDC"))
  )

caption_proc <- "Notes: V-Dem Bayesian IRT measurement model point estimates (interval scale). Higher scores denote stronger procedural democratic compliance.\n1) Media Bias (v2mebias): Impartiality of coverage. Scale: Systematic pro-incumbent bias (~ -5.0) to neutral multi-party coverage (~ +5.0).\n2) Barriers to Parties (v2psbars): Institutional hurdles for opposition. Scale: Prohibitive exclusionary barriers (~ -5.0) to unrestricted political organization (~ +5.0).\n3) Voter Registry Quality (v2elrgstry): Accuracy and inclusivity of rolls. Scale: Systematic disenfranchisement (~ -5.0) to transparent and flawless registry (~ +5.0).\n4) Voting Irregularities (v2elirreg): Direct ballot-box interference. Scale: Pervasive electoral fraud (~ -5.0) to integrity-driven ballot operations (~ +5.0)."

# 1.3 Grafik ??izimi
plot_procedural <- ggplot(df_proc_long, aes(x = year, y = Score, color = Category, group = Category)) +
  geom_line(linewidth = 1.1) +
  geom_text_repel(
    data = df_proc_long %>% filter(year == 2025),
    aes(label = sprintf("%.2f", Score)),
    direction = "y", nudge_x = 0.6, hjust = 0, size = 3.5, fontface = "bold", show.legend = FALSE, segment.color = NA
  ) +
  facet_wrap(~ Indicator, scales = "free", ncol = 2) +
  scale_color_manual(values = custom_colors) +
  scale_x_continuous(breaks = seq(2006, 2026, by = 4), expand = expansion(mult = c(0.02, 0.15))) +
  scale_y_continuous(limits = c(-1.1, 3.2), breaks = seq(-1, 3, by = 1), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Procedural democracy indicators: Germany vs. global macroeconomic groups",
    subtitle = "Analysis of electoral integrity, media impartiality, and political barriers (2006-2025)",
    x = NULL, y = NULL, caption = caption_proc
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0, color = "black"),
    plot.subtitle = element_text(size = 11, hjust = 0, color = "#4D4D4D", margin = margin(b = 15)),
    plot.caption = element_text(size = 9, color = "#4D4D4D", hjust = 0, margin = margin(t = 15), lineheight = 1.2),
    legend.position = "top", legend.justification = "left", legend.title = element_blank(),
    legend.text = element_text(size = 11, color = "black"), legend.key.width = unit(1.2, "cm"), legend.margin = margin(b = -5),
    strip.background = element_blank(), strip.text = element_text(face = "bold", size = 11, hjust = 0, color = "black", margin = margin(b = 8)),
    panel.background = element_rect(fill = "white", color = NA), panel.border = element_blank(),
    plot.background = element_rect(fill = "white", color = NA), panel.spacing = unit(1.5, "lines"), 
    panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.6), axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.ticks.length = unit(0.2, "cm"), axis.text = element_text(color = "black")
  )

ggsave("vdem_hq_plot_white_noborder.png", plot = plot_procedural, width = 15, height = 9, dpi = 600, type = "cairo", bg = "white")


# ==============================================================================
# PART 2: SUBSTANTIVE DEFINITION OF DEMOCRACY
# ==============================================================================

# 2.1 Veri Haz??rl?????? ve Hesaplama (2003-2025 Geni??letilmi?? ??er??eve)
calculate_substantive <- function(data, category_name) {
  data %>%
    group_by(year) %>%
    summarise(
      v2xeg_eqdr = mean(v2xeg_eqdr, na.rm = TRUE),
      v2pepwrsoc = mean(v2pepwrsoc, na.rm = TRUE),
      v2clsocgrp = mean(v2clsocgrp, na.rm = TRUE),
      v2xpe_exlsocgr = mean(v2xpe_exlsocgr, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(Category = category_name)
}

dev_avg_sub <- vdem %>% filter(country_name %in% imf_advanced & year >= 2003 & year <= 2025) %>% calculate_substantive("Developed")
lidc_avg_sub <- vdem %>% filter(country_name %in% imf_lidc & year >= 2003 & year <= 2025) %>% calculate_substantive("LIDC")
emg_avg_sub <- vdem %>% filter(!country_name %in% c(imf_advanced, imf_lidc, "Germany") & year >= 2003 & year <= 2025) %>% calculate_substantive("Emerging")
germany_sub <- vdem %>% filter(country_name == "Germany" & year >= 2003 & year <= 2025) %>% select(year, v2xeg_eqdr, v2pepwrsoc, v2clsocgrp, v2xpe_exlsocgr) %>% calculate_substantive("Germany")

final_substantive <- bind_rows(germany_sub, dev_avg_sub, emg_avg_sub, lidc_avg_sub)
write_excel_csv2(final_substantive, "vdem_substantive_comparative.csv")

# 2.2 G??rselle??tirme Manip??lasyonu ve ??zel Y??l Filtreleri
df_sub_long <- final_substantive %>%
  pivot_longer(cols = starts_with("v2"), names_to = "Indicator", values_to = "Score") %>%
  mutate(
    Indicator = case_when(
      Indicator == "v2xeg_eqdr" ~ "1. Equal Distribution of Resources",
      Indicator == "v2pepwrsoc" ~ "2. Power by Social Group",
      Indicator == "v2clsocgrp" ~ "3. Civil Liberties by Social Group",
      Indicator == "v2xpe_exlsocgr" ~ "4. Exclusion by Social Group"
    ),
    Category = factor(Category, levels = c("Germany", "Developed", "Emerging", "LIDC"))
  ) %>%
  filter(
    (Indicator == "4. Exclusion by Social Group" & year >= 2003 & year <= 2023) |
      (Indicator != "4. Exclusion by Social Group" & year >= 2006 & year <= 2025)
  )

# 2.3 Manuel Eksen Limitleri ????in Hayalet Veri
dummy_limits <- data.frame(
  Indicator = c(rep("1. Equal Distribution of Resources", 2),
                rep("2. Power by Social Group", 2),
                rep("3. Civil Liberties by Social Group", 2),
                rep("4. Exclusion by Social Group", 2)),
  year = c(2006, 2026, 2006, 2026, 2006, 2026, 2003, 2024), 
  Score = c(0, 1, 0, 3, 0, 4, 0, 1), 
  Category = "Germany" 
)

label_data_sub <- df_sub_long %>%
  filter(!is.na(Score)) %>%
  group_by(Indicator, Category) %>%
  filter(year == max(year)) %>%
  ungroup()

caption_sub <- "Notes: V-Dem estimates (indices and IRT scales). Higher scores denote stronger democratic compliance (except for Exclusion Index).\n1) Equal Distribution of Resources (v2xeg_eqdr): Equality in basic resource allocation. Scale: 0 (Extreme inequality) to 1 (Equal distribution).\n2) Power by Social Group (v2pepwrsoc): Political power distribution. Scale: Monopolized by one group (~ -5.0) to proportional representation (~ +5.0).\n3) Civil Liberties by Social Group (v2clsocgrp): Equality in state protection. Scale: Severe discrimination (~ -5.0) to equal liberties for all (~ +5.0).\n4) Exclusion by Social Group (v2xpe_exlsocgr): Marginalization from politics/services. Scale: 0 (No exclusion) to 1 (Systematic systemic exclusion)."

# 2.4 Grafik ??izimi
plot_substantive <- ggplot(df_sub_long, aes(x = year, y = Score, color = Category, group = Category)) +
  geom_blank(data = dummy_limits) + 
  geom_line(linewidth = 1.1, na.rm = TRUE) +
  geom_text_repel(
    data = label_data_sub,
    aes(label = sprintf("%.2f", Score)),
    direction = "y", nudge_x = 0.8, hjust = 0, size = 3.5, fontface = "bold", show.legend = FALSE, segment.color = NA     
  ) +
  facet_wrap(~ Indicator, scales = "free", ncol = 2) +
  scale_color_manual(values = custom_colors) +
  scale_y_continuous(breaks = 0:10, expand = expansion(mult = c(0, 0.05))) +
  scale_x_continuous(breaks = seq(2003, 2026, by = 4), expand = expansion(mult = c(0.02, 0))) +
  labs(
    title = "Substantive democracy indicators: Germany vs. global macroeconomic groups",
    subtitle = "Analysis of resource distribution, power allocation, and social group inclusion",
    x = NULL, y = NULL, caption = caption_sub
  ) +
  theme_minimal(base_size = 12, base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0, color = "black"),
    plot.subtitle = element_text(size = 11, hjust = 0, color = "#4D4D4D", margin = margin(b = 15)),
    plot.caption = element_text(size = 9, color = "#4D4D4D", hjust = 0, margin = margin(t = 15), lineheight = 1.2),
    legend.position = "top", legend.justification = "left", legend.title = element_blank(),
    legend.text = element_text(size = 11, color = "black"), legend.key.width = unit(1.2, "cm"), legend.margin = margin(b = -5),
    strip.background = element_blank(), strip.text = element_text(face = "bold", size = 11, hjust = 0, color = "black", margin = margin(b = 8)),
    panel.background = element_rect(fill = "white", color = NA), plot.background = element_rect(fill = "white", color = NA),
    panel.spacing = unit(1.5, "lines"), panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.6), axis.ticks = element_line(color = "black", linewidth = 0.6),
    axis.ticks.length = unit(0.2, "cm"), axis.text = element_text(color = "black")
  )

ggsave("vdem_hq_substantive_plot_manual_axes.png", plot = plot_substantive, width = 15, height = 9, dpi = 600, type = "cairo", bg = "white")
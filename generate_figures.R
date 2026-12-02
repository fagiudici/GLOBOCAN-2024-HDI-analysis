# ==============================================================================
# FIGURE 1A
# ==============================================================================
# 1. Load required packages
library(tidyverse)
library(wbstats)
library(ggrepel)

# 2. Import UNDP dataset: set R working directory to the folder containing the .csv file
df_undp <- read_csv("HDR25_Composite_indices_complete_time_series.csv", show_col_types = FALSE)

# 3. Filter individual countries and assign the 6 GLOBOCAN-style categories
df_countries <- df_undp %>%
  filter(nchar(iso3) == 3, !is.na(hdicode)) %>%
  mutate(
    globocan_group = case_when(
      iso3 == "CHN"       ~ "China",
      iso3 == "IND"       ~ "India",
      hdicode == "High"   ~ "High (but China)",
      hdicode == "Medium" ~ "Medium (but India)",
      TRUE                ~ hdicode
    )
  )

# 4. Extract HDI time series (years 1990-2023)
hdi_long <- df_countries %>%
  select(iso3, country, globocan_group, matches("^hdi_\\d{4}$")) %>%
  pivot_longer(
    cols = starts_with("hdi_"),
    names_to = "year",
    names_prefix = "hdi_",
    values_to = "hdi"
  ) %>%
  mutate(year = as.integer(year)) %>%
  filter(!is.na(hdi))

# 5. Extract total population from the same file
pop_data <- df_countries %>%
  select(iso3, matches("^pop_total_\\d{4}$")) %>%
  pivot_longer(
    cols = starts_with("pop_total_"),
    names_to = "year",
    names_prefix = "pop_total_",
    values_to = "pop"
  ) %>%
  mutate(year = as.integer(year)) %>%
  filter(!is.na(pop))

# 6. Merge HDI and population, retaining only countries with a complete time series (34 years)
df_balanced <- hdi_long %>%
  inner_join(pop_data, by = c("iso3", "year")) %>%
  group_by(iso3) %>%
  filter(n() == 34) %>%
  ungroup()

# 7. Calculate population-weighted means for the 6 categories
globocan_trends <- df_balanced %>%
  group_by(globocan_group, year) %>%
  summarise(
    hdi = weighted.mean(hdi, w = pop, na.rm = TRUE),
    .groups = "drop"
  )

# 8. Prepare short labels and color palette
globocan_trends_clean <- globocan_trends %>%
  mutate(
    label_short = case_when(
      globocan_group == "Very High"          ~ "Very High HDI",
      globocan_group == "High (but China)"   ~ "High HDI",
      globocan_group == "Medium (but India)" ~ "Medium HDI",
      globocan_group == "Low"                ~ "Low HDI",
      TRUE                                   ~ globocan_group
    )
  )

group_colors <- c(
  "Very High HDI" = "#2B73B7", # Dark blue
  "China"         = "#00B2EE", # Light blue / Cyan
  "High HDI"      = "#4DAF4A", # Green
  "India"         = "#F59322", # Orange
  "Medium HDI"    = "#E6C700", # Ochre yellow
  "Low HDI"       = "#E41A1C"  # Red
)

# 9. Set label positions on the right (year 2023)
labels_df <- globocan_trends_clean %>%
  filter(year == 2023) %>%
  mutate(
    y_pos = case_when(
      label_short == "China"    ~ hdi + 0.008,
      label_short == "High HDI" ~ hdi - 0.008,
      TRUE                      ~ hdi
    )
  )

# 10. Generate plot with grid stopping at 2023 and visible labels on the right
p <- ggplot() +
  # Individual country trajectories in the background
  geom_line(
    data = df_balanced,
    aes(x = year, y = hdi, group = iso3),
    color = "#D3D3D3", linewidth = 0.3, alpha = 0.5
  ) +
  # Dashed lines and points for the 6 categories
  geom_line(
    data = globocan_trends_clean,
    aes(x = year, y = hdi, color = label_short),
    linetype = "dashed", linewidth = 0.95
  ) +
  geom_point(
    data = globocan_trends_clean,
    aes(x = year, y = hdi, color = label_short),
    size = 1.8
  ) +
  # Colored labels to the right of 2023
  geom_text(
    data = labels_df,
    aes(x = 2023.5, y = y_pos, label = label_short, color = label_short),
    hjust = 0, vjust = 0.5,
    fontface = "bold", size = 3.6
  ) +
  scale_color_manual(values = group_colors) +
  scale_y_continuous(
    limits = c(0.180, 1.020),
    breaks = seq(0.200, 1.000, by = 0.080),
    labels = scales::number_format(accuracy = 0.001)
  ) +
  scale_x_continuous(
    breaks = seq(1990, 2023, by = 3),
    expand = expansion(mult = c(0.02, 0.01))
  ) +
  coord_cartesian(xlim = c(1990, 2023), clip = "off") +
  labs(
    x = "Year",
    y = "HDI",
    caption = "Source: UNDP Human Development Report 2025. Note: High HDI excludes China; Medium HDI excludes India."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.major = element_line(linetype = "dashed", color = "#E5E5E5"),
    panel.grid.minor = element_blank(),
    axis.ticks = element_line(color = "#CCCCCC"),
    plot.title = element_text(face = "bold", size = 12, margin = margin(b = 12)),
    plot.caption = element_text(hjust = 0, size = 8.5, color = "#555555", margin = margin(t = 10)),
    plot.margin = margin(t = 10, r = 95, b = 10, l = 10)
  )

# 11. Display and export as high-resolution PDF
print(p)
ggsave(
  filename = "HDI_GLOBOCAN_trajectories_def.pdf",
  plot = p,
  width = 10,
  height = 6.3,
  device = cairo_pdf
)

# ==============================================================================
# FIGURE 1B
# ==============================================================================
library(ggplot2)
library(readxl)
library(sf)
library(rnaturalearth) 
library(dplyr)
library(cowplot)   
library(rnaturalearthdata)
library(tidyverse)
library(viridis)
library(countrycode)
library(ggpubr)
library(patchwork)

# Import data from GLOBOCAN 2024
mappa <- read_csv("GLOBOCAN_2024.csv")
mappa_h <- subset(mappa, sex == 0 & cancer_code == 40 & type == 0)
mappa_h$HDI_Category <- factor(mappa_h$Class_HDI, levels = c('Low HDI', 'Medium HDI', 'India', 'High HDI', 'China', 'Very High HDI'))

world_map <- ne_countries(scale = "medium", returnclass = "sf")
world_no_antartide <- world_map %>% filter(continent != "Antarctica")
map_data <- left_join(world_no_antartide, mappa_h, by = c("iso_a3_eh" = "iso3"))

# 1. Table dataset
df_tabella <- data.frame(
  `ASIR*` = c(257.8, 205.8, 160.3, 103.2, 129.6, 110.7),
  `ASMR*` = c(91.8, 90.5, 87.1, 60.2, 85.2, 72.8),
  check.names = FALSE
)

# 2. Create table with header and clean grid lines
tabella_plot <- ggtexttable(
  df_tabella, 
  rows = NULL, 
  theme = ttheme(
    "minimal", 
    base_size = 8.5, 
    padding = unit(c(3.5, 3.4), "mm"),
    colnames.style = colnames_style(face = "bold", size = 8.5, fill = "white"),
    tbody.style = tbody_style(size = 8.5, fill = "white")
  )
) %>%
  # Add horizontal line below the header (ASIR* | ASMR*)
  tab_add_hline(at.row = 1:2, row.side = "top", linewidth = 1, linetype = 1) %>%
  # Add vertical line separating the two numeric columns
  tab_add_vline(at.column = 2, column.side = "left", from.row = 1, linewidth = 1, linetype = 1)

# 3. Create base map
mappa_plot <- ggplot(data = map_data) +
  geom_sf(aes(fill = HDI_Category), color = "gray20", linewidth = 0.2) +
  scale_fill_manual(
    values = c("Low HDI" = "#E41A1C", "Medium HDI" = "gold1", 
               "High HDI" = "#4DAF4A", "Very High HDI" = "#377EB8", 
               "India" = "#FCA636FF", "China" = "#00BFFF"),
    name = "HDI Category",
    na.value = "lightgray",
    breaks = c("Very High HDI", "China", "High HDI", "India", "Medium HDI", "Low HDI"),
    limits = c("Very High HDI", "China", "High HDI", "India", "Medium HDI", "Low HDI")
  ) +
  theme_minimal() +
  theme(
    legend.position = "left",          
    legend.direction = "vertical",     
    legend.key.width = unit(0.8, "cm"),
    legend.key.height = unit(0.6, "cm"),
    legend.title = element_text(size = 8.5, face = "bold", margin = margin(t = 2.5, r = 0, b = 5, l = 0)),
    legend.text = element_text(size = 8.5, margin = margin(l = 4, r = 8)),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )

# 4. Extract legend
legenda_verticale <- cowplot::get_plot_component(mappa_plot, "guide-box-left") 
# Remove legend from the main map
mappa_senza_legenda <- mappa_plot + theme(legend.position = "none")

# 5. Horizontal alignment with extra spacing between legend and table (prevents overlap)
blocco_sinistro_allineato <- plot_grid(
  legenda_verticale, 
  tabella_plot, 
  align = 'h',      
  axis = 't',       
  rel_widths = c(1.35, 0.85), # Increased spacing to prevent "Very High HDI" from touching "257.8"
  ncol = 2
) + 
  theme(plot.margin = margin(t = 0, r = 5, b = 0, l = 5, unit = "mm"))

# 6. Final composition with footnotes in the bottom-left corner
layout_finale <- wrap_plots(
  blocco_sinistro_allineato, 
  mappa_senza_legenda, 
  ncol = 2
) + 
  plot_layout(widths = c(1.75, 4.25)) + # Balanced ratio to avoid clipping the table
  plot_annotation(
    caption = "*Rates calculated per 100,000 population\nData Source: GLOBOCAN 2024 and United Nations Development Programme (UNDP) database (2022)",
    theme = theme(
      plot.caption = element_text(hjust = 0, size = 7.5, lineheight = 1.2, margin = margin(t = 15, l = 5)),
      plot.background = element_rect(fill = "white", color = NA)
    )
  )

# Display final plot and save as PDF
print(layout_finale)
ggsave(
  filename = "GLOBOCAN_2024_HDI_map_final.pdf",
  plot = layout_finale,
  width = 12,
  height = 5.2,
  units = "in",
  device = cairo_pdf
)

# ==============================================================================
# FIGURE 2
# ==============================================================================
library(scales) 
library(ggforce)   
library(ggridges)  

# --- 1. LOAD GLOBOCAN FILES ---
# GLOBOCAN file for individual cancer sites
data24 <- read_csv("GLOBOCAN2024.xlsx")
# GLOBOCAN file for all cancer sites combined
all_man <- read_csv("GLOBOCAN2024_allsites.xlsx")

# --- 2. EXTRACT CANCER SITE ORDER ---
codici_target <- c(1, 6, 7, 11, 13, 15, 16, 20, 23, 24, 25, 27, 29, 30, 31, 32, 34, 35, 36, 41)

# Determine descending order (from most frequent to least frequent)
cancer_order <- data24 %>% 
filter(cancer_code %in% codici_target, type == 0, sex == 0) %>%
  group_by(cancer_label) %>%
  summarize(mean_asr = mean(asr, na.rm = TRUE)) %>%
  arrange(desc(mean_asr)) %>%
  pull(cancer_label) %>%
  as.character()

#--- 3. HARMONIZATION AND MERGING ---
  
  dati_singole_sedi <- data24 %>%
  filter(cancer_code %in% codici_target, sex == 0) %>%
  mutate(cancer_label = as.character(cancer_label))
dati_all_sites <- all_man %>%
  filter(sex == 0) %>%
  mutate(cancer_label = "All sites") %>%
  select(any_of(colnames(dati_singole_sedi))) %>%
  mutate(cancer_label = as.character(cancer_label))
dataset_unito <- bind_rows(dati_singole_sedi, dati_all_sites)

#--- 4. FACTOR CONFIGURATION ---
  
  ridgeline_data <- dataset_unito %>%
  filter(!is.na(hdi_label), hdi_label != "NA", hdi_label != "") %>%
  filter(!is.na(cancer_label), cancer_label != "NA") %>%
  mutate(
    # Proper order for ggridges: "All sites" at the top, followed by cancers from most to least frequent
    cancer_label = factor(cancer_label, levels = c(rev(cancer_order), "All sites")),
    hdi_label = factor(hdi_label, levels = c("Low HDI", "Medium HDI", "High HDI", "Very High HDI")),
    data_type = factor(type, levels = c(0, 1), labels = c("Incidence (ASIR)", "Mortality (ASMR)"))
  )

#--- 5. ZEBRA GRID CONFIGURATION ---
  
  num_cancers <- length(levels(ridgeline_data$cancer_label))
zebra_bg <- data.frame(
  ymin = seq(1, num_cancers, by = 2) - 0.5,
  ymax = seq(1, num_cancers, by = 2) + 0.5
)
hdi_colors <- c(
  "Very High HDI" = "#377EB8",
  "High HDI"      = "#4DAF4A",
  "Medium HDI"    = "gold1",
  "Low HDI"       = "#E41A1C"
)

#--- 6. GENERATE RIDGELINE PLOT (PSEUDO-LOG SCALE) ---
  
  ridgeline_plot <- ggplot(ridgeline_data, aes(x = asr, y = cancer_label)) +
  geom_rect(data = zebra_bg, aes(ymin = ymin, ymax = ymax, xmin = -Inf, xmax = Inf),
            fill = "gray93", alpha = 0.7, inherit.aes = FALSE) +
  geom_hline(yintercept = 1:num_cancers, color = "gray75", linewidth = 0.3) +
  geom_density_ridges(
    aes(fill = hdi_label, point_color = hdi_label),
    alpha = 0.55,
    scale = 0.95,
    color = "white",
    linewidth = 0.3,
    rel_min_height = 0.005,
    # --- CONFIGURATION FOR HOLLOW, SHARP POINTS ---
    jittered_points = TRUE,
    point_shape = 21,               # Circle with separate border and fill
    point_size = 1.2,               # Optimal point size
    point_stroke = 0.5,             # Point outline thickness for sharpness
    point_alpha = 0.7,              # Higher opacity so outlines stand out clearly
    point_fill = "#FFFFFF00",       # Force full transparency inside points
    position = position_points_sina(rel_min = 0.01, rel_max = 0.99, seed = 42)
  ) +
  scale_discrete_manual(aesthetics = "point_color", values = hdi_colors, guide = "none") +
  scale_fill_manual(
    values = hdi_colors,
    name = "",
    breaks = c("Very High HDI", "High HDI", "Medium HDI", "Low HDI")
  ) +
  
 # Pseudo-logarithmic scale

scale_x_continuous(
  name = "Age-Standardized Rate per 100,000 (Pseudo-Log Scale)",
  transform = "pseudo_log",
  breaks = c(0, 1, 10, 50, 100, 200, 350),
  labels = c("0", "1", "10", "50", "100", "200", "350"),
  limits = c(0, 360),
  expand = expansion(mult = c(0, 0.05))
) +
  facet_wrap(~data_type, scales = "fixed") +
  theme_minimal() +
  theme(
    axis.title.y = element_blank(),
    axis.text.y = element_text(size = 9, color = "black", face = "bold"),
    axis.text.x = element_text(size = 8, color = "black"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "gray90", linewidth = 0.4),
    panel.spacing = unit(0.6, "lines"),
    legend.position = "top",
    legend.direction = "horizontal",
    strip.text = element_text(size = 11, face = "bold"),
    strip.background = element_rect(fill = "gray90", color = NA)
  )
print(ridgeline_plot)
ggsave(
  filename = "Figure_Ridgeline_new_point2.pdf",
  plot = ridgeline_plot,
  width = 12, height = 8, units = "in", bg = "white", device = "pdf"
)

#==============================================================================
  
  
 # FIGURE 3


#==============================================================================
  
  df2 <- read_csv("GLOBOCAN_2024.csv")
attach(df2)
str(df2)

#All cancers excluding non-melanoma skin cancer (NMSC)

HDIf <- subset(df2, sex == 0 & cancer_code == 40)
HDIf <- within(HDIf, {
  cancer <- factor(type, labels = c('incidence', 'mortality'))
})
basic <- ggplot(HDIf, aes(x = HDI_both, y = asr, color = cancer)) +
  geom_point(
    aes(size = py / 1000000),
    shape = 21,
    fill = "transparent",
    stroke = 1
  ) +
  scale_size_binned_area(
    name = "Population size (millions)",
    limits = c(10, 900),
    breaks = c(10, 100, 700)
  ) +
  labs(
    title = "All cancers excluding NMSCs",
    y = "ASR (per 100,000)", x = "HDI"
  ) +
  stat_smooth(method = "gam", se = FALSE, formula = y ~ s(x, bs = "cs", fx = TRUE, k = 4)) +
  theme_minimal()
p1 <- basic +
  theme(legend.position = "bottom") +
  scale_color_manual(values = c("steelblue", "firebrick")) +
  theme(legend.text = element_text(size = 8)) +
  theme(axis.line = element_line(color = "black", linewidth = 1)) +
  coord_cartesian(ylim = c(0, 400))
ggsave(
  filename = "All_cancers_excluding_NMSCs_HDI.pdf",
  plot = p1,
  width = 8.5,
  height = 6.5,
  units = "in",
  device = cairo_pdf
)

#Note: Figure 3A-3D panels use the same code adapted to specific tumor sites


#==============================================================================
  
  
# FIGURE 4


#==============================================================================
  
  correl <- read_csv("GLOBOCAN_2024.csv")
library(corrplot)
library(png)

#1. DATA PREPARATION AND ALIGNMENT (To prevent NAs)


#Find the list of cancer sites present in BOTH datasets to avoid discrepancies

tumori_comuni <- intersect(
  (correl %>% filter(type == 0 & sex == 0) %>% distinct(cancer_label) %>% pull()),
  (correl %>% filter(type == 1 & sex == 0) %>% distinct(cancer_label) %>% pull())
)

#2. INCIDENCE (Panel A)

all_coun <- correl %>%
  filter(type == 0 & sex == 0 & cancer_label %in% tumori_comuni) %>%
  select(country_code, cancer_label, asr) %>%
  pivot_wider(names_from = cancer_label, values_from = asr) %>%
  select(-country_code)
matrice_allc <- cor(all_coun, use = "complete.obs")

#Calculate FPC order before plotting using the native corrplot function

ordine_indici_A <- corrMatOrder(matrice_allc, order = "FPC")
ordine_tumori_A <- colnames(matrice_allc)[ordine_indici_A]

#3. MORTALITY (Panel B) - Forced to match the exact order of Panel A

all_coun_m <- correl %>%
  filter(type == 1 & sex == 0 & cancer_label %in% tumori_comuni) %>%
  select(country_code, cancer_label, asr) %>%
  pivot_wider(names_from = cancer_label, values_from = asr) %>%
  select(-country_code)
matrice_allcm <- cor(all_coun_m, use = "complete.obs")

#Apply the exact same order to both matrices so they mirror each other

matrice_allc_ordinata  <- matrice_allc[ordine_tumori_A, ordine_tumori_A]
matrice_allcm_ordinata <- matrice_allcm[ordine_tumori_A, ordine_tumori_A]

#4. BLANK OUT SEX-SPECIFIC CELLS (Without altering the ordering structure)

tumori_femminili <- c("Corpus uteri", "Breast", "Cervix uteri", "Ovary")
tumori_presenti <- intersect(tumori_femminili, colnames(matrice_allc_ordinata))
if ("Prostate" %in% colnames(matrice_allc_ordinata) & length(tumori_presenti) > 0) {
  
#Blank out Incidence
  
  matrice_allc_ordinata["Prostate", tumori_presenti] <- NA
  matrice_allc_ordinata[tumori_presenti, "Prostate"] <- NA
  
# Blank out Mortality
  
  matrice_allcm_ordinata["Prostate", tumori_presenti] <- NA
  matrice_allcm_ordinata[tumori_presenti, "Prostate"] <- NA
}

#5. EXPORT PNG FILES (Maintaining stable layout proportions)


#Panel A: Incidence (Without color bar)

png("grafico_incidenza_def.png", width = 1800, height = 1800, res = 300)
par(mar = c(2, 4, 6, 4))
corrplot(
  matrice_allc_ordinata,
  order = "original",      # Strictly retain inherited order
  type = "upper",
  diag = FALSE,
  tl.cex = 0.65,
  tl.col = "black",
  tl.srt = 45,
  cl.pos = "n",
  na.label = " "           # Blank white cell for NA values
)
dev.off()

#Panel B: Mortality (With color bar on the right)

png("grafico_mortalita_def.png", width = 2100, height = 1800, res = 300)
par(mar = c(2, 4, 6, 4))
corrplot(
  matrice_allcm_ordinata,
  order = "original",      # Retain identical order to Panel A
  type = "upper",
  diag = FALSE,
  tl.cex = 0.65,
  tl.col = "black",
  tl.srt = 45,
  cl.pos = "r",
  cl.ratio = 0.18,
  na.label = " "           # Blank white cell for NA values
)
dev.off()

#6. FINAL COMPOSITION

converti_png_in_plot <- function(nome_file) {
  img <- readPNG(nome_file)
  ggplot() +
    annotation_custom(grid::rasterGrob(img, width = unit(1, "npc"), height = unit(1, "npc")),
                      -Inf, Inf, -Inf, Inf) +
    theme_void()
}
plot_A <- converti_png_in_plot("grafico_incidenza_def.png")
plot_B <- converti_png_in_plot("grafico_mortalita_def.png")

#Symmetrical panel merge

grafico_finale <- plot_A + plot_B + plot_layout(widths = c(1800, 2100))

#Display on screen and save combined image

print(grafico_finale)
ggsave("correlation_plot.png", plot = grafico_finale,
       width = 13, height = 6, dpi = 300)

#==============================================================================
  
  
#FIGURE 5


#==============================================================================
  
library(ggplot2)
library(dplyr)
library(sf)
library(rnaturalearth)
library(patchwork)

#1. LOAD AND PREPARE MAP DATA

mappa <- readXL("data_def24.xlsx",
                rownames = FALSE, header = TRUE, na = "", sheet = "Sheet 1", stringsAsFactors = TRUE)
mappa_h <- subset(mappa, sex == 0 & cancer_code == 40 & type == 0)
mappa_h$HDI_Category <- factor(mappa_h$Class_HDI,
                               levels = c('Low HDI', 'Medium HDI', 'India', 'China', 'High HDI', 'Very High HDI'))
world_map <- ne_countries(scale = "medium", returnclass = "sf")
world_no_antartide <- world_map %>% filter(continent != "Antarctica")
map_data <- left_join(world_no_antartide, mappa_h, by = c("iso_a3_eh" = "iso3"))

#Common theme style for all maps (including centered caption for "n=...")

stile_mappa <- theme_minimal() +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title.y = element_blank(), # Hide Y-axis label
    plot.title = element_text(size = 11, face = "bold", hjust = 0),
    # Format X-axis title as an attached map subtitle
    axis.title.x = element_text(hjust = 0.5, size = 9.5, color = "gray25", margin = margin(t = 2))
  )

#2. GENERATE THE 6 MAPS

VH <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "white", "Medium HDI" = "white", "High HDI" = "white",
                               "Very High HDI" = "#377EB8", "India" = "white", "China" = "white"),
                    guide = "none", na.value = "white") +
  labs(title = "A Very high Human Development Index", x = "(n= 1,663 millions)") +
  stile_mappa
H <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "white", "Medium HDI" = "white", "High HDI" = "#4DAF4A",
                               "Very High HDI" = "white", "India" = "white", "China" = "white"),
                    guide = "none", na.value = "white") +
  labs(title = "B High Human Development Index", x = "(n= 1,372 millions)") +
  stile_mappa
China <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "white", "Medium HDI" = "white", "High HDI" = "white",
                               "Very High HDI" = "white", "India" = "white", "China" = "#00BFFF"),
                    guide = "none", na.value = "white") +
  labs(title = "C China", x = "(n=1,406 millions)") +
  stile_mappa
M <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "white", "Medium HDI" = "gold1", "High HDI" = "white",
                               "Very High HDI" = "white", "India" = "white", "China" = "white"),
                    guide = "none", na.value = "white") +
  labs(title = "D Medium Human Development Index", x = "(n=899 millions)") +
  stile_mappa
India <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "white", "Medium HDI" = "white", "High HDI" = "white",
                               "Very High HDI" = "white", "India" = "#FCA636FF", "China" = "white"),
                    guide = "none", na.value = "white") +
  labs(title = "E India", x = "(n=1,451 millions)") +
  stile_mappa
Low <- ggplot(data = map_data) +
  geom_sf(aes(fill = Class_HDI), color = "gray20", size = 0.2) +
  scale_fill_manual(values = c("Low HDI" = "#E41A1C", "Medium HDI" = "white", "High HDI" = "white",
                               "Very High HDI" = "white", "India" = "white", "China" = "white"),
                    guide = "none", na.value = "white") +
  labs(title = "F Low Human Development Index", x = "(n=1,321 millions)") +
  stile_mappa

#3. LOAD DATA AND CREATE PYRAMID BAR CHARTS

incimf <- readXL("data_asr_24.xlsx",
                 rownames = FALSE, header = TRUE, na = "", sheet = "fig8", stringsAsFactors = TRUE)

#Cancer site label dictionary

nomi_tumori <- c(
  "1" = "Lip,Oral Cavity", "6" = "Oesophagus", "7" = "Stomach",
  "11" = "Liver", "15" = "Lung", "20" = "Breast",
  "23" = "Cervix Uteri", "24" = "Corpus Uteri", "25" = "Ovary",
  "27" = "Prostate", "30" = "Bladder", "32" = "Thyroid",
  "34" = "NHL", "41" = "Colorectum"
)

#Function to uniformly generate each pyramid bar chart

crea_piramide <- function(paese, codici, label_asse_x = "") {
  df_plot <- incimf %>%
    filter(country_code == paese, cancer_code %in% codici) %>%
    mutate(
      code = nomi_tumori[as.character(cancer_code)],
      Value = ifelse(sex == "Man", -new_cases, new_cases),
      code = reorder(code, abs(Value), FUN = sum)
    )
  ggplot(df_plot, aes(x = code, y = Value, fill = sex)) +
    geom_bar(stat = "identity", width = 0.8) +
    coord_flip() +
    scale_y_continuous(labels = abs, limits = c(-1150, 1280), breaks = c(-1000, -500, 0, 500, 1000)) +
    labs(title = "", y = label_asse_x, x = "") +
    theme_minimal() +
    theme(
      legend.title = element_blank(),
      panel.grid.minor = element_blank(),
      axis.text.y = element_text(size = 8.5)
    ) +
    geom_text(
      aes(label = abs(Value), hjust = ifelse(Value < 0, 1.15, -0.2), vjust = 0.5),
      size = 2.6
    ) +
    scale_fill_manual(values = c("Man" = "steelblue", "Woman" = "pink"))
}

#Generate the 6 pyramid bar charts

plotVH     <- crea_piramide("Very High HDI", c(7, 15, 20, 24, 27, 30, 41))
plotHIGH   <- crea_piramide("High HDI but China", c(7, 32, 23, 20, 27, 11, 15, 41))
plotCHINA  <- crea_piramide("China", c(7, 6, 32, 23, 20, 27, 11, 15, 41))
plotMEDIUM <- crea_piramide("Medium HDI but India", c(7, 25, 23, 20, 27, 11, 15, 41))
plotINDIA  <- crea_piramide("India", c(1, 7, 6, 25, 23, 20, 15, 41), label_asse_x = "New cases in 2024 (thousands)")
plotLOW    <- crea_piramide("Low HDI", c(1, 23, 20, 34, 27, 25, 11, 41), label_asse_x = "New cases in 2024 (thousands)")

#4. ASSEMBLE FINAL PANEL

panel_HDI_inci <- (VH | plotVH | H | plotHIGH) /
  (China | plotCHINA | M | plotMEDIUM) /
  (India | plotINDIA | Low | plotLOW)
panel_finale <- panel_HDI_inci +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
panel_finale
ggsave("Figure_5_GLOBOCAN2024.png", plot = panel_finale, width = 14, height = 7, dpi = 300, bg = "white")

#==============================================================================
  
  
#FIGURE 6A


#==============================================================================
  
  risk74 <- readXL("data_asr_24.xlsx", rownames = FALSE,
                   header = TRUE, na = "", sheet = "cuminci_20", stringsAsFactors = TRUE)
str(risk74)

#Both sexes

risk74$cancer <- factor(risk74$Type, labels = c('incidence', 'mortality'))
both_plot <- risk74 %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative.risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative.risk, Cumulative.risk))
cumFM <- ggplot(both_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-6, 6)) + # Display absolute values on axis (without minus sign)
  labs(title = "Worldwide",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = ifelse(Cumulative.risk == 1, "1.0", as.character(Cumulative.risk)),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2),
                vjust = 0.5),
            size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
cumFM
ggsave(
  filename = "Worldwide_Cumulative_Risk_0_74.pdf",
  plot = cumFM,
  width = 8.5,
  height = 7,
  units = "in",
  device = cairo_pdf
)

#==============================================================================
  
  
#FIGURE 6 PANEL (B-G)


#==============================================================================
  
  riskHDI <- readXL("data_asr_24.xlsx", rownames = FALSE,
                    header = TRUE, na = "", sheet = "cuminctop10", stringsAsFactors = TRUE)
str(riskHDI)
VeryHigh <- subset(riskHDI, HDI == "Very High")
VeryHigh$cancer <- factor(VeryHigh$Type, labels = c('incidence', 'mortality'))
VHigh_plot <- VeryHigh %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumVH <- ggplot(VHigh_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-9, 9)) + # Display absolute values on axis (without minus sign)
  labs(title = "B) Very High HDI",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = abs(Cumulative_risk),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2),
                vjust = 0.5),
            size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
High <- subset(riskHDI, HDI == "High but China")
High$cancer <- factor(High$Type, labels = c('incidence', 'mortality'))
High_plot <- High %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumH <- ggplot(High_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-9, 9)) + # Display absolute values on axis (without minus sign)
  labs(title = "C) High HDI but China",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = abs(Cumulative_risk),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2),
                vjust = 0.5),
            size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
China <- subset(riskHDI, HDI == "China")
China$cancer <- factor(China$Type, labels = c('incidence', 'mortality'))
China_plot <- China %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumChina <- ggplot(China_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +
  scale_y_continuous(labels = abs, limits = c(-9, 9)) +
  labs(
    title = "D) China",
    y = "Cumulative risk: Birth to age 74 years (%)",
    x = ""
  ) +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  
#Bar text labels

geom_text(aes(
  label = abs(Cumulative_risk),
  hjust = ifelse(Cumulative_risk_plot < 0, 1.2, -0.2)),
  size = 3
) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
Medium <- subset(riskHDI, HDI == "Medium but India")
Medium$cancer <- factor(Medium$Type, labels = c('incidence', 'mortality'))
Medium_plot <- Medium %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumMedium <- ggplot(Medium_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-9, 9)) + # Display absolute values on axis (without minus sign)
  labs(title = "E) Medium HDI but India",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = abs(Cumulative_risk),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2),
                vjust = 0.5),
            size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
India <- subset(riskHDI, HDI == "India")
India$cancer <- factor(India$Type, labels = c('incidence', 'mortality'))
India_plot <- India %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumIndia <- ggplot(India_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-9, 9)) + # Display absolute values on axis (without minus sign)
  labs(title = "F) India",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = abs(Cumulative_risk),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2),
                vjust = 0.5),
            size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))
Low <- subset(riskHDI, HDI == "Low")
Low$cancer <- factor(Low$Type, labels = c('incidence', 'mortality'))
Low_plot <- Low %>%
  group_by(Cancer) %>%
  mutate(Incidence_Value = Cumulative_risk[Type == 0]) %>%
  ungroup() %>%
  mutate(Cancer = fct_reorder(Cancer, Incidence_Value, .desc = FALSE)) %>%
  mutate(Cumulative_risk_plot = ifelse(Type == 0, -Cumulative_risk, Cumulative_risk))
cumLow <- ggplot(Low_plot, aes(x = Cancer, y = Cumulative_risk_plot, fill = cancer)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-9, 9)) + # Display absolute values on axis (without minus sign)
  labs(title = "G) Low HDI",
       y = "Cumulative risk: Birth to age 74 years (%)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = sprintf("%.1f", abs(Cumulative_risk)),
                hjust = ifelse(Cumulative_risk_plot < 0, 1.1, -0.2), vjust = 0.5), size = 3) +
  scale_fill_manual(values = c("incidence" = "steelblue", "mortality" = "firebrick"))

#1. Combine plots

mappa_tumori <- (cumVH | cumH | cumChina) / (cumMedium | cumIndia | cumLow)
mappa_tumori_finale <- mappa_tumori +
  plot_layout(
    guides = "collect",
    axes = "collect"
  ) +
  
#Expand numerical axis limits to prevent clipping of outer bar labels

scale_y_continuous(labels = abs, limits = c(-10.5, 10.5), breaks = seq(-8, 8, by = 4)) &
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    # Add top margin padding to accommodate text labels
    plot.margin = margin(t = 20, r = 20, b = 5, l = 5, unit = "pt")
  )

#Display final combined plot

mappa_tumori_finale
ggsave(
  filename = "Cumulative_Risk_HDI_groups_6panels.pdf",
  plot = mappa_tumori_finale,
  width = 14,
  height = 9.5,
  units = "in",
  device = cairo_pdf
)

#==============================================================================
  
  
  #SUPPLEMENTARY FIGURE


#==============================================================================
  
  suppFig <- readXL("data_def24.xlsx",
                    rownames = FALSE, header = TRUE, na = "", sheet = "suppFig", stringsAsFactors = TRUE)
df_plot <- suppFig %>%
  mutate(Value = ifelse(Sex == "Man", -cases_new, cases_new)) %>%
  mutate(Label = reorder(Label, abs(Value), FUN = sum))
plotSupp <- ggplot(df_plot, aes(x = Label, y = Value, fill = Sex)) +
  geom_bar(stat = "identity", width = 0.8) +
  coord_flip() +  # Flip coordinates for horizontal bars
  scale_y_continuous(labels = abs, limits = c(-2800, 2800)) + # Display absolute values on axis (without minus sign)
  labs(title = "",
       y = "New Cases in 2024 (thousands)", x = "") +
  theme_minimal() +
  theme(legend.title = element_blank()) +
  geom_text(aes(label = abs(Value),
                hjust = ifelse(Value < 0, 1.2, -0.2)), # -0.2 aligns right, 1.2 aligns left
            vjust = 0.5,
            size = 2.8) +
  scale_fill_manual(values = c("Man" = "steelblue", "Woman" = "pink"))
ggsave(
  filename = "SuppFig_New_Cases_2024_pyramid.pdf",
  plot = plotSupp,
  width = 8.5,
  height = 7,
  units = "in",
  device = cairo_pdf
)
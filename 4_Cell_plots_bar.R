################################################################################
### analysis of cell concentrations
### PURE PLYR VERSION
################################################################################

# load packages
library(openxlsx)
library(plyr)
library(tidyr)
library(ggplot2)
library(rstatix)
library(ggpubr)
library(cowplot)
library(grid)
library(scales)

################################################################################
# 0) Read data
################################################################################
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

data <- read.xlsx("../Output_Data/Cell_tidy.xlsx", sheet = 1)
data <- as.data.frame(data)

# clean basic columns
data$Treatment       <- trimws(as.character(data$Treatment))
data$Replication     <- trimws(as.character(data$Replication))
data$Latin_phylum    <- trimws(as.character(data$Latin_phylum))
data$Latin_species   <- trimws(as.character(data$Latin_species))
data$Morphology      <- trimws(as.character(data$Morphology))
data$Cells_mL        <- as.numeric(as.character(data$Cells_mL))
data$Biovolume_mm3_L <- as.numeric(as.character(data$Biovolume_mm3_L))

################################################################################
# 1) Orders and colors
################################################################################
phylum_order <- c(
  "Bacillariophyta",
  "Chlorophyta",
  "Cryptophyta",
  "Cyanophyta",
  "Dinophyta",
  "Euglenophyta"
)

phylum_cols <- c(
  "Bacillariophyta" = "#F1C40F",
  "Chlorophyta"     = "#A8D98C",
  "Cryptophyta"     = "grey70",
  "Cyanophyta"      = "#A9D0E6",
  "Dinophyta"       = "#E84C3D",
  "Euglenophyta"    = "#F2A7D1"
)

trt_levels <- c(
  "Initial","0N0P","0N0.05P","0N0.1P","0N0.2P",
  "2N0P","2N0.05P","2N0.1P","2N0.2P"
)

################################################################################
# 2) CELL CONCENTRATION: stacked phylum bars + one-sided SD
################################################################################
cell_rep <- ddply(
  data,
  .(Treatment, Replication, Latin_phylum),
  summarise,
  Cells = sum(Cells_mL, na.rm = TRUE)
)

cell_stat <- ddply(
  cell_rep,
  .(Treatment, Latin_phylum),
  summarise,
  Cells_mean = mean(Cells, na.rm = TRUE),
  Cells_sd   = ifelse(sum(!is.na(Cells)) > 1, sd(Cells, na.rm = TRUE), NA_real_),
  n          = sum(!is.na(Cells))
)

cell_stat <- cell_stat[cell_stat$Treatment %in% trt_levels, ]
cell_stat$Treatment    <- factor(cell_stat$Treatment, levels = trt_levels)
cell_stat$Latin_phylum <- factor(as.character(cell_stat$Latin_phylum), levels = phylum_order)

total_rep <- ddply(
  cell_rep,
  .(Treatment, Replication),
  summarise,
  TotalCells = sum(Cells, na.rm = TRUE)
)

total_stat <- ddply(
  total_rep,
  .(Treatment),
  summarise,
  Total_mean = mean(TotalCells, na.rm = TRUE),
  Total_sd   = ifelse(sum(!is.na(TotalCells)) > 1, sd(TotalCells, na.rm = TRUE), NA_real_),
  n          = sum(!is.na(TotalCells))
)

total_stat <- total_stat[total_stat$Treatment %in% trt_levels, ]
total_stat$Treatment <- factor(total_stat$Treatment, levels = trt_levels)
total_err <- transform(total_stat, ymin = Total_mean, ymax = Total_mean + Total_sd)

letters_cells <- data.frame(
  Treatment = c("0N0P","0N0.05P","0N0.1P","0N0.2P",
                "2N0P","2N0.05P","2N0.1P","2N0.2P"),
  label = c("d","bc","bc","b","d","c","a","a")
)

offset_cells <- 7000
sig_cells <- merge(letters_cells, total_err[, c("Treatment","ymax")], by = "Treatment", all.x = TRUE)
sig_cells$y <- sig_cells$ymax + offset_cells
sig_cells$Treatment <- factor(sig_cells$Treatment, levels = trt_levels)

p_cells_stack <- ggplot(cell_stat, aes(x = Treatment, y = Cells_mean, fill = Latin_phylum)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  geom_errorbar(
    data = total_err,
    aes(x = Treatment, ymin = ymin, ymax = ymax),
    inherit.aes = FALSE,
    width = 0.22, linewidth = 0.5, color = "black", na.rm = TRUE
  ) +
  geom_text(
    data = sig_cells,
    aes(x = Treatment, y = y, label = label),
    inherit.aes = FALSE,
    size = 6, family = "sans"
  ) +
  scale_y_continuous(
    limits = c(0, 200000),
    breaks = seq(0, 200000, by = 30000),
    labels = scales::label_number(big.mark = ","),
    expand = c(0, 0)
  ) +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(
    x = NULL,
    y = expression(paste("Cell concentration (cells mL"^-1, ")")),
    fill = NULL
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, family = "sans"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_cells_stack)

ggsave(
  "../Output_Figures/Cells_stacked.jpg",
  p_cells_stack, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 3) BIOVOLUME: stacked phylum bars + one-sided SD from stack top
################################################################################
bio_rep <- ddply(
  data,
  .(Treatment, Replication, Latin_phylum),
  summarise,
  Bio = sum(Biovolume_mm3_L, na.rm = TRUE)
)

bio_stat <- ddply(
  bio_rep,
  .(Treatment, Latin_phylum),
  summarise,
  Bio_mean = mean(Bio, na.rm = TRUE),
  Bio_sd   = ifelse(sum(!is.na(Bio)) > 1, sd(Bio, na.rm = TRUE), NA_real_),
  n        = sum(!is.na(Bio))
)

bio_stat <- bio_stat[bio_stat$Treatment %in% trt_levels, ]
bio_stat$Treatment    <- factor(bio_stat$Treatment, levels = trt_levels)
bio_stat$Latin_phylum <- factor(as.character(bio_stat$Latin_phylum), levels = phylum_order)

total_rep_bio <- ddply(
  bio_rep,
  .(Treatment, Replication),
  summarise,
  TotalBio = sum(Bio, na.rm = TRUE)
)

total_stat_bio <- ddply(
  total_rep_bio,
  .(Treatment),
  summarise,
  Total_mean = mean(TotalBio, na.rm = TRUE),
  Total_sd   = ifelse(sum(!is.na(TotalBio)) > 1, sd(TotalBio, na.rm = TRUE), NA_real_),
  n          = sum(!is.na(TotalBio))
)

total_stat_bio <- total_stat_bio[total_stat_bio$Treatment %in% trt_levels, ]
total_stat_bio$Treatment <- factor(total_stat_bio$Treatment, levels = trt_levels)

stack_top_bio <- ddply(
  bio_stat,
  .(Treatment),
  summarise,
  Stack_mean = sum(Bio_mean, na.rm = TRUE)
)

stack_top_bio$Treatment <- as.character(stack_top_bio$Treatment)
total_stat_bio$Treatment <- as.character(total_stat_bio$Treatment)

total_err2_bio <- merge(
  stack_top_bio,
  total_stat_bio[, c("Treatment","Total_sd")],
  by = "Treatment",
  all.x = TRUE
)

total_err2_bio$ymin <- total_err2_bio$Stack_mean
total_err2_bio$ymax <- total_err2_bio$Stack_mean + total_err2_bio$Total_sd
total_err2_bio$Treatment <- factor(total_err2_bio$Treatment, levels = trt_levels)

letters_bio <- data.frame(
  Treatment = c("0N0P","0N0.05P","0N0.1P","0N0.2P",
                "2N0P","2N0.05P","2N0.1P","2N0.2P"),
  label = c("d","cd","bc","bc","d","cd","a","ab")
)

offset_bio <- 3
sig_bio <- merge(letters_bio, total_err2_bio[, c("Treatment","ymax")], by = "Treatment", all.x = TRUE)
sig_bio$y <- sig_bio$ymax + offset_bio
sig_bio$Treatment <- factor(sig_bio$Treatment, levels = trt_levels)

p_bio_stack <- ggplot(bio_stat, aes(x = Treatment, y = Bio_mean, fill = Latin_phylum)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  geom_errorbar(
    data = total_err2_bio,
    aes(x = Treatment, ymin = ymin, ymax = ymax),
    inherit.aes = FALSE,
    width = 0.22, linewidth = 0.5, color = "black", na.rm = TRUE
  ) +
  geom_text(
    data = sig_bio,
    aes(x = Treatment, y = y, label = label),
    inherit.aes = FALSE,
    size = 6, family = "sans"
  ) +
  scale_y_continuous(
    limits = c(0, 88),
    breaks = seq(0, 88, by = 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(ylim = c(0, 88)) +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(
    x = NULL,
    y = expression(paste("Biovolume (", "mm"^3, " L"^-1, ")")),
    fill = NULL
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, family = "sans"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_bio_stack)

ggsave(
  "../Output_Figures/Biovolume_stacked.jpg",
  p_bio_stack, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 4) SPECIES RICHNESS stacked by phylum + one-sided SD from stack top
################################################################################
rich_data <- data[
  !is.na(data$Latin_species) &
    data$Latin_species != "" &
    !is.na(data$Cells_mL) &
    data$Cells_mL > 0,
]

rich_rep <- ddply(
  rich_data,
  .(Treatment, Replication, Latin_phylum),
  summarise,
  Rich = length(unique(Latin_species[!is.na(Latin_species) & Latin_species != ""]))
)

rich_stat <- ddply(
  rich_rep,
  .(Treatment, Latin_phylum),
  summarise,
  Rich_mean = mean(Rich, na.rm = TRUE),
  Rich_sd   = ifelse(sum(!is.na(Rich)) > 1, sd(Rich, na.rm = TRUE), NA_real_),
  n         = sum(!is.na(Rich))
)

rich_stat <- rich_stat[rich_stat$Treatment %in% trt_levels, ]
rich_stat$Treatment    <- factor(rich_stat$Treatment, levels = trt_levels)
rich_stat$Latin_phylum <- factor(as.character(rich_stat$Latin_phylum), levels = phylum_order)

total_rich_rep <- ddply(
  rich_rep,
  .(Treatment, Replication),
  summarise,
  TotalRich = sum(Rich, na.rm = TRUE)
)

total_rich_stat <- ddply(
  total_rich_rep,
  .(Treatment),
  summarise,
  Total_mean = mean(TotalRich, na.rm = TRUE),
  Total_sd   = ifelse(sum(!is.na(TotalRich)) > 1, sd(TotalRich, na.rm = TRUE), NA_real_),
  n          = sum(!is.na(TotalRich))
)

total_rich_stat <- total_rich_stat[total_rich_stat$Treatment %in% trt_levels, ]
total_rich_stat$Treatment <- factor(total_rich_stat$Treatment, levels = trt_levels)

stack_top_rich <- ddply(
  rich_stat,
  .(Treatment),
  summarise,
  Stack_mean = sum(Rich_mean, na.rm = TRUE)
)

stack_top_rich$Treatment <- as.character(stack_top_rich$Treatment)
total_rich_stat$Treatment <- as.character(total_rich_stat$Treatment)

total_rich_err <- merge(
  stack_top_rich,
  total_rich_stat,
  by = "Treatment",
  all.x = TRUE
)

total_rich_err$ymin <- total_rich_err$Stack_mean
total_rich_err$ymax <- total_rich_err$Stack_mean + total_rich_err$Total_sd
total_rich_err$Treatment <- factor(total_rich_err$Treatment, levels = trt_levels)
rich_stat$Treatment <- factor(rich_stat$Treatment, levels = trt_levels)

letters_rich <- data.frame(
  Treatment = c("0N0P","0N0.05P","0N0.1P","0N0.2P",
                "2N0P","2N0.05P","2N0.1P","2N0.2P"),
  label = c("d","c","abc","abc","d","bc","a","ab")
)

offset_rich <- 3
sig_rich <- merge(letters_rich, total_rich_err[, c("Treatment","ymax")], by = "Treatment", all.x = TRUE)
sig_rich$y <- sig_rich$ymax + offset_rich
sig_rich$Treatment <- factor(sig_rich$Treatment, levels = trt_levels)

p_rich_stack <- ggplot(rich_stat, aes(x = Treatment, y = Rich_mean, fill = Latin_phylum)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  geom_errorbar(
    data = total_rich_err,
    aes(x = Treatment, ymin = ymin, ymax = ymax),
    inherit.aes = FALSE,
    width = 0.22, linewidth = 0.5, color = "black", na.rm = TRUE
  ) +
  geom_text(
    data = sig_rich,
    aes(x = Treatment, y = y, label = label),
    inherit.aes = FALSE,
    size = 6, family = "sans"
  ) +
  scale_y_continuous(breaks = seq(0, 75, 20), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 75)) +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(x = NULL, y = "Number of species", fill = NULL) +
  theme(
    text = element_text(size = 20, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1, family = "sans"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_rich_stack)

ggsave(
  "../Output_Figures/Species_richness_stacked.jpg",
  p_rich_stack, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 5) CELL PROPORTION
################################################################################
cell_percent <- ddply(
  cell_stat,
  .(Treatment),
  transform,
  Percent = Cells_mean / sum(Cells_mean, na.rm = TRUE) * 100
)

p_cells_percent <- ggplot(cell_percent, aes(x = Treatment, y = Percent, fill = Latin_phylum)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  scale_y_continuous(breaks = seq(0, 100, 20), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 100)) +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(x = NULL, y = "Proportion of cell number (%)", fill = NULL) +
  theme(
    text = element_text(size = 20, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_cells_percent)

ggsave(
  "../Output_Figures/Cells_percent_stacked.jpg",
  p_cells_percent, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 6) BIOVOLUME PROPORTION
################################################################################
bio_percent <- ddply(
  bio_stat,
  .(Treatment),
  transform,
  Percent = Bio_mean / sum(Bio_mean, na.rm = TRUE) * 100
)

p_bio_percent <- ggplot(bio_percent, aes(x = Treatment, y = Percent, fill = Latin_phylum)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  scale_y_continuous(breaks = seq(0, 100, 20), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, 100)) +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(x = NULL, y = "Proportion of biovolume (%)", fill = NULL) +
  theme(
    text = element_text(size = 20, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_bio_percent)

ggsave(
  "../Output_Figures/Bio_percent_stacked.jpg",
  p_bio_percent, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 7) DIVERSITY INDICES (PURE PLYR)
################################################################################
df <- data
df <- as.data.frame(df)

df$Treatment     <- trimws(as.character(df$Treatment))
df$Replication   <- trimws(as.character(df$Replication))
df$Latin_species <- trimws(as.character(df$Latin_species))
df$Cells_mL      <- as.numeric(as.character(df$Cells_mL))

df <- df[!is.na(df$Latin_species) & df$Latin_species != "", ]

df_sp <- ddply(
  df,
  .(Treatment, Replication, Latin_species),
  summarise,
  Cells_sp = sum(Cells_mL, na.rm = TRUE)
)

div_rep_trt <- ddply(
  df_sp,
  .(Treatment, Replication),
  summarise,
  N = sum(Cells_sp, na.rm = TRUE),
  S = length(unique(Latin_species[!is.na(Latin_species) & Latin_species != ""]))
)

df_sp2 <- merge(
  df_sp,
  div_rep_trt[, c("Treatment", "Replication", "N")],
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

df_sp2$pi <- ifelse(df_sp2$N > 0, df_sp2$Cells_sp / df_sp2$N, NA_real_)
df_sp2$plogp <- ifelse(!is.na(df_sp2$pi) & df_sp2$pi > 0, df_sp2$pi * log(df_sp2$pi), 0)

shannon_df <- ddply(
  df_sp2,
  .(Treatment, Replication),
  summarise,
  Shannon = -sum(plogp, na.rm = TRUE)
)

div_rep_trt <- merge(
  div_rep_trt,
  shannon_df,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

div_rep_trt$Margalef <- ifelse(
  !is.na(div_rep_trt$N) & div_rep_trt$N > 0 &
    !is.na(div_rep_trt$S) & div_rep_trt$S > 1,
  (div_rep_trt$S - 1) / log(div_rep_trt$N),
  NA_real_
)

div_rep_trt$Pielou <- ifelse(
  !is.na(div_rep_trt$S) & div_rep_trt$S > 1 &
    !is.na(div_rep_trt$Shannon),
  div_rep_trt$Shannon / log(div_rep_trt$S),
  NA_real_
)

div_rep_trt <- as.data.frame(div_rep_trt)
div_rep_trt$Treatment <- factor(div_rep_trt$Treatment, levels = trt_levels)

trt_cols <- c(
  "Initial"  = "black",
  "0N0P"     = "#E41A1C",
  "0N0.05P"  = "#377EB8",
  "0N0.1P"   = "#4DAF4A",
  "0N0.2P"   = "#984EA3",
  "2N0P"     = "#FF7F00",
  "2N0.05P"  = "#1BB3B3",
  "2N0.1P"   = "#8B4C4C",
  "2N0.2P"   = "#9E9D24"
)

################################################################################
# 8) Pielou boxplot
################################################################################
p_pielou <- ggplot(div_rep_trt, aes(x = Treatment, y = Pielou, color = Treatment)) +
  geom_boxplot(width = 0.55, fill = NA, linewidth = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 1.0, alpha = 0.85) +
  stat_summary(fun = mean, geom = "point", size = 2, shape = 16) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), linewidth = 0.5, color = "red") +
  scale_color_manual(values = trt_cols, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)
  ) +
  labs(x = NULL, y = "Pielou's evenness index") +
  coord_cartesian(ylim = c(0.5, 1.0)) +
  stat_pvalue_manual(
    data.frame(
      group1 = c("0N0.05P","2N0P","2N0P","2N0P"),
      group2 = c("0N0.2P","2N0.05P","2N0.1P","2N0.2P"),
      label  = c("*","***","*","***"),
      y.position = c(0.91, 0.92, 0.95, 0.98)
    ),
    xmin = "group1", xmax = "group2", label = "label",
    y.position = "y.position", tip.length = 0.01,
    bracket.size = 0.6, size = 6
  ) +
  stat_pvalue_manual(
    data.frame(
      group1 = c("0N0P","0N0.2P"),
      group2 = c("2N0P","2N0.2P"),
      label  = c("*","**"),
      y.position = c(0.61, 0.56)
    ),
    xmin = "group1", xmax = "group2", label = "label",
    y.position = "y.position", tip.length = -0.01,
    bracket.size = 0.6, size = 6
  )

print(p_pielou)

ggsave(
  "../Output_Figures/Pielou_box_mean_letters.jpg",
  p_pielou, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 9) Margalef boxplot
################################################################################
p_marglef <- ggplot(div_rep_trt, aes(x = Treatment, y = Margalef, color = Treatment)) +
  geom_boxplot(width = 0.55, fill = NA, linewidth = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 1.0, alpha = 0.85) +
  stat_summary(fun = mean, geom = "point", size = 2, shape = 16) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), linewidth = 0.5, color = "red") +
  scale_color_manual(values = trt_cols, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)
  ) +
  labs(x = NULL, y = "Margalef’s richness index") +
  coord_cartesian(ylim = c(0, 6.5)) +
  stat_pvalue_manual(
    data.frame(
      group1 = c("0N0P","0N0P","0N0P","2N0P","2N0P","2N0P"),
      group2 = c("0N0.05P","0N0.1P","0N0.2P","2N0.05P","2N0.1P","2N0.2P"),
      label  = c("**","***","***","**","***","***"),
      y.position = c(5.5, 5.8, 6.1, 5.5, 5.8, 6.1)
    ),
    xmin = "group1", xmax = "group2", label = "label",
    y.position = "y.position", tip.length = 0.01,
    bracket.size = 0.6, size = 6
  )

print(p_marglef)

ggsave(
  "../Output_Figures/Marglef_box_mean_letters.jpg",
  p_marglef, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 10) Shannon boxplot
################################################################################
p_shannon <- ggplot(div_rep_trt, aes(x = Treatment, y = Shannon, color = Treatment)) +
  geom_boxplot(width = 0.55, fill = NA, linewidth = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 1.0, alpha = 0.85) +
  stat_summary(fun = mean, geom = "point", size = 2, shape = 16) +
  stat_summary(fun = mean, geom = "line", aes(group = 1), linewidth = 0.5, color = "red") +
  scale_color_manual(values = trt_cols, drop = FALSE) +
  theme_classic(base_size = 19, base_family = "sans") +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)
  ) +
  labs(x = NULL, y = "Shannon-Wiener diversity index") +
  coord_cartesian(ylim = c(0, 5)) +
  stat_pvalue_manual(
    data.frame(
      group1 = c("0N0P","0N0.05P","0N0.05P","0N0P","0N0P","2N0.05P","2N0P","2N0P"),
      group2 = c("0N0.05P","0N0.1P","0N0.2P","0N0.1P","0N0.2P","2N0.1P","2N0.1P","2N0.2P"),
      label  = c("***","*","*","***","***","*","**","*"),
      y.position = c(3.5, 3.8, 4.1, 4.4, 4.7, 4.1, 4.4, 4.7)
    ),
    xmin = "group1", xmax = "group2", label = "label",
    y.position = "y.position", tip.length = 0.01,
    bracket.size = 0.6, size = 6
  ) +
  stat_pvalue_manual(
    data.frame(
      group1 = c("0N0.2P"),
      group2 = c("2N0.2P"),
      label  = c("*"),
      y.position = c(1.5)
    ),
    xmin = "group1", xmax = "group2", label = "label",
    y.position = "y.position", tip.length = -0.01,
    bracket.size = 0.6, size = 6
  )

print(p_shannon)

ggsave(
  "../Output_Figures/Shannon_box_mean_letters.jpg",
  p_shannon, width = 6, height = 4.7, dpi = 300
)

################################################################################
# 11) Cyanophyta contribution to total cell concentration (%)
################################################################################
cy_total_rep <- ddply(
  data,
  .(Treatment, Replication),
  summarise,
  Total_cells = sum(Cells_mL, na.rm = TRUE)
)

cy_cyano_rep <- ddply(
  data[data$Latin_phylum == "Cyanophyta", ],
  .(Treatment, Replication),
  summarise,
  Cyano_cells = sum(Cells_mL, na.rm = TRUE)
)

cy_box <- merge(
  cy_total_rep,
  cy_cyano_rep,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

cy_box$Cyano_cells[is.na(cy_box$Cyano_cells)] <- 0
cy_box$Cyano_percent <- ifelse(cy_box$Total_cells > 0, cy_box$Cyano_cells / cy_box$Total_cells * 100, 0)

trt_box <- c("Initial","0N0P","0N0.05P","0N0.1P","0N0.2P",
             "2N0P","2N0.05P","2N0.1P","2N0.2P")
cy_box <- cy_box[cy_box$Treatment %in% trt_box, ]

cy_box$P_num <- NA_real_
cy_box$P_num[cy_box$Treatment == "Initial"]  <- -0.03
cy_box$P_num[cy_box$Treatment == "0N0P"]     <- 0
cy_box$P_num[cy_box$Treatment == "2N0P"]     <- 0
cy_box$P_num[cy_box$Treatment == "0N0.05P"]  <- 0.05
cy_box$P_num[cy_box$Treatment == "2N0.05P"]  <- 0.05
cy_box$P_num[cy_box$Treatment == "0N0.1P"]   <- 0.10
cy_box$P_num[cy_box$Treatment == "2N0.1P"]   <- 0.10
cy_box$P_num[cy_box$Treatment == "0N0.2P"]   <- 0.20
cy_box$P_num[cy_box$Treatment == "2N0.2P"]   <- 0.20

cy_box$N_group <- NA_character_
cy_box$N_group[cy_box$Treatment == "Initial"] <- "Initial"
cy_box$N_group[grepl("^0N", cy_box$Treatment)] <- "0N"
cy_box$N_group[grepl("^2N", cy_box$Treatment)] <- "2N"
cy_box$N_group <- factor(cy_box$N_group, levels = c("Initial", "0N", "2N"))

cy_box$x_plot <- cy_box$P_num
offset_x <- 0.008
cy_box$x_plot[cy_box$N_group == "0N"] <- cy_box$P_num[cy_box$N_group == "0N"] - offset_x
cy_box$x_plot[cy_box$N_group == "2N"] <- cy_box$P_num[cy_box$N_group == "2N"] + offset_x
cy_box$x_plot[cy_box$N_group == "Initial"] <- -0.03

n_cols_box <- c("Initial" = "grey70", "0N" = "#F4A261", "2N" = "#7DB7E8")

p_cyano_percent_box <- ggplot(cy_box, aes(y = Cyano_percent, fill = N_group)) +
  geom_boxplot(
    aes(x = x_plot, group = interaction(P_num, N_group)),
    outlier.shape = NA, width = 0.012, color = "black"
  ) +
  geom_jitter(
    aes(x = x_plot, group = interaction(P_num, N_group)),
    width = 0.003, size = 1.8, alpha = 0.85,
    shape = 21, color = "black", stroke = 0.3
  ) +
  scale_fill_manual(values = n_cols_box, drop = FALSE) +
  scale_x_continuous(
    breaks = c(-0.03, 0, 0.05, 0.10, 0.20),
    labels = c("Initial", "0", "0.05", "0.1", "0.2"),
    limits = c(-0.05, 0.22),
    expand = c(0, 0)
  ) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = c(0, 0)) +
  theme_classic(base_size = 24, base_family = "sans") +
  labs(
    x = expression("DIP addition (" * mg~L^{-1} * ")"),
    y = "Cyanophyta to total \ncell concentration (%)",
    fill = NULL
  ) +
  theme(
    legend.position = c(0.7, 0.1),
    legend.direction = "horizontal",
    axis.text.x = element_text(color = "black"),
    axis.text.y = element_text(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_cyano_percent_box)

ggsave(
  "../Output_Figures/Cyanophyta_percent_boxplot_by_P_N.jpg",
  p_cyano_percent_box, width = 8, height = 5.8, dpi = 300
)

################################################################################
# 12) Shape composition (% of total cells)
################################################################################
group_levels <- c(
  "Filamentous",
  "Colonial",
  "Unicellular-colonial",
  "Other_cyano",
  "Non_cyano"
)

data$Treatment   <- trimws(as.character(data$Treatment))
data$Replication <- trimws(as.character(data$Replication))
data$Cells_mL    <- as.numeric(as.character(data$Cells_mL))
data$Morphology  <- trimws(as.character(data$Morphology))
data$Morphology  <- factor(data$Morphology, levels = group_levels)

shape_rep <- ddply(
  data,
  .(Treatment, Replication, Morphology),
  summarise,
  Shape_cells = sum(Cells_mL, na.rm = TRUE)
)

shape_total_rep <- ddply(
  data,
  .(Treatment, Replication),
  summarise,
  Total_cells = sum(Cells_mL, na.rm = TRUE)
)

rep_grid <- unique(shape_total_rep[, c("Treatment", "Replication")])
group_grid <- data.frame(
  Morphology = factor(group_levels, levels = group_levels),
  stringsAsFactors = FALSE
)

full_grid <- merge(rep_grid, group_grid, by = NULL)

shape_rep_full <- merge(
  full_grid,
  shape_rep,
  by = c("Treatment", "Replication", "Morphology"),
  all.x = TRUE
)

shape_rep_full$Shape_cells[is.na(shape_rep_full$Shape_cells)] <- 0

shape_rep_full <- merge(
  shape_rep_full,
  shape_total_rep,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

shape_rep_full$Percent_rep <- ifelse(
  shape_rep_full$Total_cells > 0,
  shape_rep_full$Shape_cells / shape_rep_full$Total_cells * 100,
  0
)

shape_percent <- ddply(
  shape_rep_full,
  .(Treatment, Morphology),
  summarise,
  Percent_mean = mean(Percent_rep, na.rm = TRUE),
  Percent_sd   = ifelse(sum(!is.na(Percent_rep)) > 1, sd(Percent_rep, na.rm = TRUE), NA_real_),
  n            = sum(!is.na(Percent_rep))
)

shape_percent <- ddply(
  shape_percent,
  .(Treatment),
  transform,
  Percent = if(sum(Percent_mean, na.rm = TRUE) > 0) {
    Percent_mean / sum(Percent_mean, na.rm = TRUE) * 100
  } else {
    0
  }
)

shape_percent$Treatment  <- factor(shape_percent$Treatment, levels = trt_levels)
shape_percent$Morphology <- factor(shape_percent$Morphology, levels = group_levels)

group_cols <- c(
  "Filamentous"          = "red2",
  "Colonial"             = "blue1",
  "Unicellular-colonial" = "orange",
  "Other_cyano"          = "purple",
  "Non_cyano"            = "grey80"
)

p_shape_percent <- ggplot(shape_percent, aes(x = Treatment, y = Percent, fill = Morphology)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = c(0, 0)) +
  scale_fill_manual(values = group_cols, breaks = group_levels, drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(
    x = expression("磷添加量 (" * mg~L^{-1} * ")"),
    y = "细胞数百分比 (%)",
    fill = NULL
  ) +
  theme(
    text = element_text(size = 20, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1, family = "sans"),
    axis.text.y = element_text(family = "sans"),
    axis.title  = element_text(family = "sans"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_shape_percent)

ggsave(
  "../Output_Figures/Shape_percent_stacked1.jpg",
  p_shape_percent, width = 6.8, height = 4.8, dpi = 300
)

write.xlsx(
  shape_percent,
  "../Output_Data/Shape_percent_stacked_data.xlsx",
  rowNames = FALSE
)

################################################################################
# 13) Shape composition (%): merge Colonial + Unicellular-colonial
################################################################################
shape_percent$Morphology_plot <- as.character(shape_percent$Morphology)
shape_percent$Morphology_plot[
  shape_percent$Morphology %in% c("Colonial", "Unicellular-colonial")
] <- "Colonial"

shape_percent_plot <- ddply(
  shape_percent,
  .(Treatment, Morphology_plot),
  summarise,
  Percent = sum(Percent, na.rm = TRUE)
)

group_levels_plot <- c(
  "Filamentous",
  "Colonial",
  "Other_cyano",
  "Non_cyano"
)

shape_percent_plot$Morphology_plot <- factor(
  shape_percent_plot$Morphology_plot,
  levels = rev(group_levels_plot)
)

shape_percent_plot$Treatment <- factor(
  shape_percent_plot$Treatment,
  levels = levels(shape_percent$Treatment)
)

group_cols_plot <- c(
  "Filamentous" = "red2",
  "Colonial"    = "blue1",
  "Other_cyano" = "purple",
  "Non_cyano"   = "grey80"
)

p_shape_percent2 <- ggplot(shape_percent_plot, aes(x = Treatment, y = Percent, fill = Morphology_plot)) +
  geom_col(position = "stack", width = 0.75, color = "black", linewidth = 0.3) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = c(0, 0)) +
  scale_fill_manual(values = group_cols_plot, breaks = rev(group_levels_plot), drop = FALSE) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(
    x = expression("DIP addition (" * mg~L^{-1} * ")"),
    y = "Cyanophyta to total \ncell concentration (%)",
    fill = NULL
  ) +
  theme(
    text = element_text(size = 20, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_shape_percent2)

ggsave(
  "../Output_Figures/Shape_percent_stacked2.jpg",
  p_shape_percent2, width = 6.8, height = 4.8, dpi = 300
)

################################################################################
# 14) Export legend separately (Shape composition)
################################################################################
legend_df <- data.frame(
  x = 1:length(group_levels_plot),
  y = 1,
  Morphology_plot = factor(group_levels_plot, levels = group_levels_plot)
)

p_legend_shape <- ggplot(legend_df, aes(x = x, y = y, fill = Morphology_plot)) +
  geom_col() +
  scale_fill_manual(
    values = group_cols_plot,
    breaks = group_levels_plot,
    labels = group_levels_plot,
    drop = FALSE
  ) +
  guides(
    fill = guide_legend(
      nrow = 1,
      byrow = TRUE,
      keywidth = unit(6, "mm"),
      keyheight = unit(6, "mm")
    )
  ) +
  theme_void(base_family = "sans") +
  theme(
    text = element_text(family = "sans"),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 16, family = "sans")
  )

legend_shape <- cowplot::get_legend(p_legend_shape)

ggsave(
  "../Output_Figures/Shape_percent_legend.jpg",
  legend_shape, width = 6.5, height = 1, dpi = 300, bg = "white"
)

################################################################################
# 15) Cyanophyta contribution boxplot: Initial + 0N only
################################################################################
cy_total_rep <- ddply(
  data,
  .(Treatment, Replication),
  summarise,
  Total_cells = sum(Cells_mL, na.rm = TRUE)
)

cy_cyano_rep <- ddply(
  data[data$Latin_phylum == "Cyanophyta", ],
  .(Treatment, Replication),
  summarise,
  Cyano_cells = sum(Cells_mL, na.rm = TRUE)
)

cy_box <- merge(
  cy_total_rep,
  cy_cyano_rep,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

cy_box$Cyano_cells[is.na(cy_box$Cyano_cells)] <- 0
cy_box$Cyano_percent <- ifelse(cy_box$Total_cells > 0, cy_box$Cyano_cells / cy_box$Total_cells * 100, 0)

trt_box <- c("Initial", "0N0P", "0N0.05P", "0N0.1P", "0N0.2P")
cy_box <- cy_box[cy_box$Treatment %in% trt_box, ]

cy_box$P_num <- NA_real_
cy_box$P_num[cy_box$Treatment == "Initial"]  <- -0.03
cy_box$P_num[cy_box$Treatment == "0N0P"]     <- 0
cy_box$P_num[cy_box$Treatment == "0N0.05P"]  <- 0.05
cy_box$P_num[cy_box$Treatment == "0N0.1P"]   <- 0.10
cy_box$P_num[cy_box$Treatment == "0N0.2P"]   <- 0.20

cy_box$N_group <- NA_character_
cy_box$N_group[cy_box$Treatment == "Initial"] <- "Initial"
cy_box$N_group[grepl("^0N", cy_box$Treatment)] <- "0N"
cy_box$N_group <- factor(cy_box$N_group, levels = c("Initial", "0N"))

cy_box$x_plot <- cy_box$P_num
cy_box$x_plot[cy_box$N_group == "Initial"] <- -0.03
cy_box$x_plot[cy_box$N_group == "0N"]      <- cy_box$P_num[cy_box$N_group == "0N"]

n_cols_box2 <- c(
  "Initial" = "grey70",
  "0N"      = "#F4A261"
)

p_cyano_percent_box2 <- ggplot(cy_box, aes(y = Cyano_percent, fill = N_group)) +
  geom_boxplot(
    aes(x = x_plot, group = interaction(P_num, N_group)),
    outlier.shape = NA,
    width = 0.012,
    color = "black"
  ) +
  geom_jitter(
    aes(x = x_plot, group = interaction(P_num, N_group)),
    width = 0.003,
    size = 1.8,
    alpha = 0.85,
    shape = 21,
    color = "black",
    stroke = 0.3
  ) +
  scale_fill_manual(values = n_cols_box2, drop = FALSE) +
  scale_x_continuous(
    breaks = c(-0.03, 0, 0.05, 0.10, 0.20),
    labels = c("Initial", "0", "0.05", "0.1", "0.2"),
    limits = c(-0.05, 0.22),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  theme_classic(base_size = 24, base_family = "sans") +
  labs(
    x = expression("DIP addition (" * mg~L^{-1} * ")"),
    y = "Cyanophyta to total \ncell concentration (%)",
    fill = NULL
  ) +
  theme(
    legend.position = c(0.72, 0.1),
    legend.direction = "horizontal",
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )

print(p_cyano_percent_box2)

ggsave(
  "../Output_Figures/Cyanophyta_percent_boxplot_by_P_Initial_0N.jpg",
  p_cyano_percent_box2, width = 8, height = 5.8, dpi = 300
)

################################################################################
# 16) Shape composition (%): Initial + 0N only
################################################################################
data_sub <- data[data$Treatment %in% trt_box, ]

group_levels <- c(
  "Filamentous",
  "Colonial",
  "Unicellular-colonial",
  "Other_cyano",
  "Non_cyano"
)

data_sub$Morphology <- factor(data_sub$Morphology, levels = group_levels)

shape_rep <- ddply(
  data_sub,
  .(Treatment, Replication, Morphology),
  summarise,
  Shape_cells = sum(Cells_mL, na.rm = TRUE)
)

shape_total_rep <- ddply(
  data_sub,
  .(Treatment, Replication),
  summarise,
  Total_cells = sum(Cells_mL, na.rm = TRUE)
)

rep_grid <- unique(shape_total_rep[, c("Treatment", "Replication")])

group_grid <- data.frame(
  Morphology = factor(group_levels, levels = group_levels),
  stringsAsFactors = FALSE
)

full_grid <- merge(rep_grid, group_grid, by = NULL)

shape_rep_full <- merge(
  full_grid,
  shape_rep,
  by = c("Treatment", "Replication", "Morphology"),
  all.x = TRUE
)

shape_rep_full$Shape_cells[is.na(shape_rep_full$Shape_cells)] <- 0

shape_rep_full <- merge(
  shape_rep_full,
  shape_total_rep,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

shape_rep_full$Percent_rep <- ifelse(
  shape_rep_full$Total_cells > 0,
  shape_rep_full$Shape_cells / shape_rep_full$Total_cells * 100,
  0
)

shape_percent_0N <- ddply(
  shape_rep_full,
  .(Treatment, Morphology),
  summarise,
  Percent_mean = mean(Percent_rep, na.rm = TRUE),
  Percent_sd   = ifelse(sum(!is.na(Percent_rep)) > 1, sd(Percent_rep, na.rm = TRUE), NA_real_),
  n            = sum(!is.na(Percent_rep))
)

shape_percent_0N <- ddply(
  shape_percent_0N,
  .(Treatment),
  transform,
  Percent = if(sum(Percent_mean, na.rm = TRUE) > 0) {
    Percent_mean / sum(Percent_mean, na.rm = TRUE) * 100
  } else {
    0
  }
)

shape_percent_0N$Treatment <- factor(shape_percent_0N$Treatment, levels = trt_box)
shape_percent_0N$Morphology <- factor(shape_percent_0N$Morphology, levels = group_levels)

shape_percent_0N$Morphology_plot <- as.character(shape_percent_0N$Morphology)
shape_percent_0N$Morphology_plot[
  shape_percent_0N$Morphology %in% c("Colonial", "Unicellular-colonial")
] <- "Colonial"

shape_percent_plot_0N <- ddply(
  shape_percent_0N,
  .(Treatment, Morphology_plot),
  summarise,
  Percent = sum(Percent, na.rm = TRUE)
)

group_levels_plot <- c(
  "Filamentous",
  "Colonial",
  "Other_cyano",
  "Non_cyano"
)

shape_percent_plot_0N$Morphology_plot <- factor(
  shape_percent_plot_0N$Morphology_plot,
  levels = rev(group_levels_plot)
)

shape_percent_plot_0N$Treatment <- factor(
  shape_percent_plot_0N$Treatment,
  levels = trt_box
)

group_cols_plot <- c(
  "Filamentous" = "red2",
  "Colonial"    = "blue1",
  "Other_cyano" = "purple",
  "Non_cyano"   = "grey80"
)

p_shape_percent_0N <- ggplot(
  shape_percent_plot_0N,
  aes(x = Treatment, y = Percent, fill = Morphology_plot)
) +
  geom_col(
    position = "stack",
    width = 0.75,
    color = "black",
    linewidth = 0.3
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  scale_fill_manual(
    values = group_cols_plot,
    breaks = rev(group_levels_plot),
    drop = FALSE
  ) +
  theme_classic(base_size = 20, base_family = "sans") +
  labs(
    x = expression("DIP addition (" * mg~L^{-1} * ")"),
    y = "Cyanophyta to total \ncell concentration (%)",
    fill = NULL
  ) +
  theme(
    text = element_text(size = 24, family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1, family = "sans"),
    axis.text.y = element_text(family = "sans"),
    axis.title  = element_text(family = "sans"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none"
  )

print(p_shape_percent_0N)

ggsave(
  "../Output_Figures/Shape_percent_stacked2_Initial_0N.jpg",
  p_shape_percent_0N, width = 8, height = 5.2, dpi = 300
)


# 11) Export shared legend  --- corrected version
################################################################################
legend_df <- data.frame(
  Latin_phylum = factor(phylum_order, levels = phylum_order),
  dummy_x = 1,
  dummy_y = 1
)

p_legend <- ggplot(legend_df, aes(x = dummy_x, y = dummy_y, fill = Latin_phylum)) +
  geom_col() +
  scale_fill_manual(values = phylum_cols, breaks = phylum_order, drop = FALSE) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_void(base_family = "sans") +
  theme(
    text = element_text(family = "sans"),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 14, family = "sans"),
    legend.key.size = unit(0.8, "cm")
  )

legend <- cowplot::get_legend(p_legend)

ggsave(
  "../Output_Figures/Total_legend.jpg",
  plot = legend, width = 10, height = 1, dpi = 300)


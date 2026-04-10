library(openxlsx)
library(plyr)
library(ggplot2)
library(multcompView)
library(scales)

################################################################################
# 0) Path
################################################################################
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

dir.create("../Output_Figures", showWarnings = FALSE, recursive = TRUE)

################################################################################
# 1) Read data
################################################################################
df <- read.xlsx("../Output_Data/Cell_tidy.xlsx", sheet = 1)
df <- as.data.frame(df, stringsAsFactors = FALSE)

df$Treatment    <- trimws(as.character(df$Treatment))
df$Replication  <- trimws(as.character(df$Replication))
df$Latin_phylum <- trimws(as.character(df$Latin_phylum))
df$Genus_Latin  <- trimws(as.character(df$Genus_Latin))
df$Cells_mL     <- as.numeric(as.character(df$Cells_mL))

df_cyano <- df[df$Latin_phylum == "Cyanophyta", , drop = FALSE]

################################################################################
# 2) Colors: Genus_Latin -> Color
################################################################################
genus_color_df <- read.xlsx("../../../08_Reference/Algae_color.xlsx")
genus_color_df <- as.data.frame(genus_color_df, stringsAsFactors = FALSE)

genus_color_df$Genus_Latin <- trimws(as.character(genus_color_df$Genus_Latin))
genus_color_df$Color       <- as.character(genus_color_df$Color)

genus_cols <- setNames(genus_color_df$Color, genus_color_df$Genus_Latin)

################################################################################
# 3) Treatment order
################################################################################
trt_order_plot <- c(
  "Initial",
  "0N0P", "0N0.05P", "0N0.1P", "0N0.2P",
  "2N0P", "2N0.05P", "2N0.1P", "2N0.2P"
)

################################################################################
# 4) Summarise replicate level: Treatment × Replication × Genus_Latin
################################################################################
sum_rep <- ddply(
  df_cyano,
  .variables = c("Treatment", "Replication", "Genus_Latin"),
  .fun = function(x){
    data.frame(Cells_group = sum(x$Cells_mL, na.rm = TRUE))
  }
)

################################################################################
# 5) Complete missing Genus_Latin within each replicate as 0
################################################################################
rep_keys <- unique(sum_rep[, c("Treatment", "Replication")])

# use color table order as legend order
genus_order_legend <- genus_color_df$Genus_Latin
genus_order_legend <- genus_order_legend[genus_order_legend %in% unique(sum_rep$Genus_Latin)]
genus_order_legend <- unique(genus_order_legend)

# stack order = reverse
genus_order_stack <- rev(genus_order_legend)

all_rep_groups <- merge(
  rep_keys,
  data.frame(Genus_Latin = genus_order_legend, stringsAsFactors = FALSE),
  by = NULL
)

sum_rep2 <- merge(
  all_rep_groups,
  sum_rep,
  by = c("Treatment", "Replication", "Genus_Latin"),
  all.x = TRUE
)

sum_rep2$Cells_group[is.na(sum_rep2$Cells_group)] <- 0

################################################################################
# 6) Absolute-value stacked bar data
################################################################################
plot_cells <- ddply(
  sum_rep2,
  .variables = c("Treatment", "Genus_Latin"),
  .fun = function(x){
    data.frame(Cells_mean = mean(x$Cells_group, na.rm = TRUE))
  }
)

# total cells per replicate
rep_total <- ddply(
  sum_rep2,
  .variables = c("Treatment", "Replication"),
  .fun = function(x){
    data.frame(Total_cells = sum(x$Cells_group, na.rm = TRUE))
  }
)

# total mean ± sd per treatment
total_bar <- ddply(
  rep_total,
  .variables = c("Treatment"),
  .fun = function(x){
    data.frame(
      Total_mean = mean(x$Total_cells, na.rm = TRUE),
      Total_sd   = sd(x$Total_cells, na.rm = TRUE)
    )
  }
)

################################################################################
# 7) Factor order
################################################################################
trt_levels_use <- trt_order_plot[trt_order_plot %in% unique(sum_rep2$Treatment)]

plot_cells$Treatment   <- factor(plot_cells$Treatment, levels = trt_levels_use)
total_bar$Treatment    <- factor(total_bar$Treatment, levels = trt_levels_use)
rep_total$Treatment    <- factor(rep_total$Treatment, levels = trt_levels_use)
plot_cells$Genus_Latin <- factor(plot_cells$Genus_Latin, levels = genus_order_stack)

plot_cells <- plot_cells[order(plot_cells$Treatment, plot_cells$Genus_Latin), ]
total_bar  <- total_bar[order(total_bar$Treatment), ]
rep_total  <- rep_total[order(rep_total$Treatment), ]

################################################################################
# 8) Check stacked bar top == total mean
################################################################################
check_cells <- ddply(
  plot_cells,
  .variables = c("Treatment"),
  .fun = function(x){
    data.frame(Stack_sum = sum(x$Cells_mean, na.rm = TRUE))
  }
)

check_cells <- merge(check_cells, total_bar, by = "Treatment", all.x = TRUE)
cat("\n===== check absolute bars =====\n")
print(check_cells)

################################################################################
# 9) Significance analysis: ANOVA + Tukey + letters
#    a = highest mean
################################################################################
sig_dat <- rep_total
sig_dat <- sig_dat[!is.na(sig_dat$Total_cells), , drop = FALSE]
sig_dat$Treatment <- factor(as.character(sig_dat$Treatment), levels = trt_levels_use)

# remove unused levels
sig_dat <- droplevels(sig_dat)

fit <- aov(Total_cells ~ Treatment, data = sig_dat)
cat("\n===== ANOVA =====\n")
print(summary(fit))

tuk <- TukeyHSD(fit)
cat("\n===== TukeyHSD =====\n")
print(tuk)

# Tukey p values
tuk_p <- tuk$Treatment[, "p adj"]
letters_obj <- multcompView::multcompLetters(tuk_p)

# raw letters
letters_df <- data.frame(
  Treatment   = names(letters_obj$Letters),
  Letters_raw = letters_obj$Letters,
  stringsAsFactors = FALSE
)

# treatment mean order: highest mean gets "a"
mean_rank <- total_bar
mean_rank$Treatment_chr <- as.character(mean_rank$Treatment)
mean_rank <- mean_rank[order(-mean_rank$Total_mean), , drop = FALSE]

ordered_treatments_sig <- mean_rank$Treatment_chr[
  mean_rank$Treatment_chr %in% letters_df$Treatment
]

letters_df$Treatment <- factor(letters_df$Treatment, levels = ordered_treatments_sig)
letters_df <- letters_df[order(letters_df$Treatment), , drop = FALSE]

# remap letters so highest mean group starts with a
unique_letter_patterns <- unique(letters_df$Letters_raw)
new_letter_map <- setNames(letters[seq_along(unique_letter_patterns)], unique_letter_patterns)
letters_df$Letters <- new_letter_map[letters_df$Letters_raw]

# turn Treatment back to character for safe merge
letters_df$Treatment <- as.character(letters_df$Treatment)

# merge with total bar for plotting
total_bar2 <- total_bar
total_bar2$Treatment <- as.character(total_bar2$Treatment)

sig_plot <- merge(
  letters_df[, c("Treatment", "Letters")],
  total_bar2[, c("Treatment", "Total_mean", "Total_sd")],
  by = "Treatment",
  all.x = TRUE,
  sort = FALSE
)

sig_plot <- sig_plot[match(trt_levels_use, sig_plot$Treatment), , drop = FALSE]
sig_plot <- sig_plot[!is.na(sig_plot$Treatment), , drop = FALSE]

# position letters above error bar
y_offset <- 0.05 * max(total_bar2$Total_mean + total_bar2$Total_sd, na.rm = TRUE)
sig_plot$y <- sig_plot$Total_mean + sig_plot$Total_sd + y_offset

# back to factor for plotting
sig_plot$Treatment <- factor(sig_plot$Treatment, levels = trt_levels_use)

cat("\n===== significance letters =====\n")
print(sig_plot[, c("Treatment", "Letters", "Total_mean", "Total_sd", "y")])

################################################################################
# 10) Plot 1: Cells_mL stacked bar + one-sided error bar + significance letters
################################################################################
p1 <- ggplot(plot_cells, aes(x = Treatment, y = Cells_mean, fill = Genus_Latin)) +
  geom_col(width = 0.75, colour = NA) +
  geom_errorbar(
    data = total_bar,
    aes(x = Treatment, ymin = Total_mean, ymax = Total_mean + Total_sd),
    inherit.aes = FALSE,
    width = 0.18,
    linewidth = 0.5,
    color = "black"
  ) +
  geom_text(
    data = sig_plot,
    aes(x = Treatment, y = y, label = Letters),
    inherit.aes = FALSE,
    size = 6,
    family = "sans"
  ) +
  scale_fill_manual(
    values = genus_cols,
    breaks = genus_order_legend,
    drop = FALSE,
    na.value = "grey80"
  ) +
  scale_y_continuous(
    labels = scales::label_number(big.mark = ","),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = expression("Cell concentration (cells " * mL^{-1} * ")"),
    fill = NULL
  ) +
  theme_classic(base_size = 20, base_family = "sans") +
  theme(
    text = element_text(family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text   = element_text(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none",
    panel.grid = element_blank()
  )

print(p1)

################################################################################
# 11) Percent within each replicate
################################################################################
rep_total2 <- ddply(
  sum_rep2,
  .variables = c("Treatment", "Replication"),
  .fun = function(x){
    data.frame(Total_cells = sum(x$Cells_group, na.rm = TRUE))
  }
)

sum_rep3 <- merge(
  sum_rep2,
  rep_total2,
  by = c("Treatment", "Replication"),
  all.x = TRUE
)

sum_rep3$Percent <- ifelse(
  sum_rep3$Total_cells > 0,
  sum_rep3$Cells_group / sum_rep3$Total_cells * 100,
  0
)

################################################################################
# 12) Mean percent across replicates
################################################################################
sum_mean_pct <- ddply(
  sum_rep3,
  .variables = c("Treatment", "Genus_Latin"),
  .fun = function(x){
    data.frame(Percent = mean(x$Percent, na.rm = TRUE))
  }
)

################################################################################
# 13) Add all wanted combinations
################################################################################
wanted_keys <- data.frame(Treatment = trt_levels_use, stringsAsFactors = FALSE)

plot_template <- merge(
  wanted_keys,
  data.frame(Genus_Latin = genus_order_legend, stringsAsFactors = FALSE),
  by = NULL
)

plot_pct <- merge(
  plot_template,
  sum_mean_pct,
  by = c("Treatment", "Genus_Latin"),
  all.x = TRUE
)

plot_pct$Percent[is.na(plot_pct$Percent)] <- 0

################################################################################
# 14) Factor order
################################################################################
plot_pct$Treatment   <- factor(plot_pct$Treatment, levels = trt_levels_use)
plot_pct$Genus_Latin <- factor(plot_pct$Genus_Latin, levels = genus_order_stack)

plot_pct <- plot_pct[order(plot_pct$Treatment, plot_pct$Genus_Latin), ]

################################################################################
# 15) Force each bar sum = 100
################################################################################
plot_pct <- ddply(
  plot_pct,
  .(Treatment),
  function(x){
    s <- sum(x$Percent, na.rm = TRUE)
    if(s > 0){
      x$Percent <- x$Percent / s * 100
    }
    x
  }
)

################################################################################
# 16) Checks
################################################################################
cat("\n===== check percent sums =====\n")
check_sum <- ddply(
  plot_pct,
  .variables = c("Treatment"),
  .fun = function(x){
    data.frame(total_percent = sum(x$Percent, na.rm = TRUE))
  }
)
print(check_sum)

################################################################################
# 17) Plot 2: percentage stacked bar
################################################################################
p2 <- ggplot(plot_pct, aes(x = Treatment, y = Percent, fill = Genus_Latin)) +
  geom_col(width = 0.75, colour = NA, position = "stack") +
  scale_fill_manual(
    values = genus_cols,
    breaks = genus_order_legend,
    drop = FALSE,
    na.value = "grey80"
  ) +
  scale_y_continuous(
    breaks = c(0, 20, 40, 60, 80, 100),
    expand = c(0, 0)
  ) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(
    x = NULL,
    y = "Proportion of cell number (%)",
    fill = NULL
  ) +
  theme_classic(base_size = 20, base_family = "sans") +
  theme(
    text = element_text(family = "sans"),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text   = element_text(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "none",
    panel.grid = element_blank()
  )

print(p2)

################################################################################
# 18) Save
################################################################################
ggsave(
  "../Output_Figures/Cyano_cells_bar.jpg",
  plot = p1,
  width = 6,
  height = 4.7,
  dpi = 300
)

ggsave(
  "../Output_Figures/Cyano_percent_bar.jpg",
  plot = p2,
  width = 6,
  height = 4.7,
  dpi = 300
)
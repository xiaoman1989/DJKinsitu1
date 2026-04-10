################################################################################
## Growth rate (mu) - tidy long table + Top10 plot by treatment (FINAL)
## Data structure in Excel:
## - Row1 (col4:end): Species_CN
## - Row2 (col4:end): Species_Latin
## - Row3 (col4:end): Phylum_CN (e.g., 蓝藻/绿藻/硅藻/...)
## - Col1-3: meta (Treatment, Replication, SampleID)
## - Row4:end: growth rate values (may include #NUM!, blanks, etc.)
##
## Requirements implemented:
## 1) Tidy long output columns:
##    Treatment, Replication, Phylum_CN, Phylum_Latin, Species_CN, Species_Latin,
##    Species_Latin2, GrowthRate
## 2) NA / non-numeric / Excel errors treated as 0 for mean & sd
## 3) Species_Latin2: "Raphidiopsis raciborskii" -> "R. raciborskii"
## 4) Phylum_Latin mapping (given)
## 5) Plot uses Species_Latin2 (x, italic) + Phylum_Latin (fill)
## 6) Treatment order fixed by trt_levels
## 7) Panel titles: (A) 0N0P, (B) 0N0.05P, ...; smaller like panel labels
## 8) One legend only, placed top (change to bottom if needed)
################################################################################

library(openxlsx)
library(plyr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# ----------------------------
# 0) Path + read (RAW, no header)
# ----------------------------
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

infile <- "../Output_Data/species_growthrates.xlsx"
df_raw <- read.xlsx(infile, sheet = 1, colNames = FALSE)

# ----------------------------
# 1) Treatment order (fixed)
# ----------------------------
trt_levels <- c("0N0P","0N0.05P","0N0.1P","0N0.2P",
                "2N0P","2N0.05P","2N0.1P","2N0.2P")

# ----------------------------
# 2) Define meta cols and species cols
# ----------------------------
meta_cols <- 1:3
sp_cols   <- 4:ncol(df_raw)

# ----------------------------
# 3) Extract multi-row headers for species columns
# ----------------------------
trim <- function(x) {
  x <- as.character(x)
  x <- gsub("^\\s+|\\s+$", "", x)
  x
}

Species_CN    <- trim(as.character(unlist(df_raw[1, sp_cols])))
Species_Latin <- trim(as.character(unlist(df_raw[2, sp_cols])))
Phylum_CN     <- trim(as.character(unlist(df_raw[3, sp_cols])))

# Fill empty latin names to avoid errors
Species_Latin[Species_Latin == "" | is.na(Species_Latin)] <-
  paste0("Species_", which(Species_Latin == "" | is.na(Species_Latin)))

# If duplicated latin names exist, make unique
if (any(duplicated(Species_Latin))) {
  Species_Latin <- make.unique(Species_Latin)
}

# Species_Latin2: "Genus species" -> "G. species"
to_latin2 <- function(x){
  x <- trim(x)
  if (is.na(x) || x == "") return(NA_character_)
  
  # 多空格归一
  x2 <- gsub("\\s+", " ", x)
  
  # 规则1：如果是 "Genus sp." / "Genus spp." / 以 sp./spp. 结尾 => 不变
  # （同时兼容末尾没有点的 sp / spp）
  if (grepl("\\bsp\\.?$|\\bspp\\.?$", x2, ignore.case = TRUE)) {
    return(x2)
  }
  
  # 规则2：标准二名法（至少两个词）=> 缩写属名
  parts <- unlist(strsplit(x2, " "))
  if (length(parts) >= 2) {
    genus <- parts[1]
    sp    <- parts[2]
    return(paste0(substr(genus, 1, 1), ". ", sp))
  }
  
  # 其他情况（只有一个词等）=> 原样返回
  return(x2)
}

Species_Latin2 <- vapply(Species_Latin, to_latin2, character(1))

# Phylum map (CN -> Latin)
phylum_map <- c(
  "蓝藻" = "Cyanophyta",
  "绿藻" = "Chlorophyta",
  "硅藻" = "Bacillariophyta",
  "隐藻" = "Cryptophyta",
  "甲藻" = "Dinophyta",
  "裸藻" = "Euglenophyta",
  "金藻" = "Chrysophyta"
)
Phylum_Latin <- unname(phylum_map[Phylum_CN])

species_info <- data.frame(
  Species_CN     = Species_CN,
  Species_Latin  = Species_Latin,
  Species_Latin2 = Species_Latin2,
  Phylum_CN      = Phylum_CN,
  Phylum_Latin   = Phylum_Latin,
  stringsAsFactors = FALSE
)

dir.create("../Output_Data", showWarnings = FALSE, recursive = TRUE)
write.xlsx(species_info, "../Output_Data/species_info.xlsx", overwrite = TRUE)

# ----------------------------
# 4) Data starts from row 4
# ----------------------------
df_dat <- df_raw[-c(1:3), ]

# meta
meta_df <- df_dat[, meta_cols, drop = FALSE]
colnames(meta_df) <- c("Treatment", "Replication", "SampleID")
meta_df$Treatment   <- as.character(meta_df$Treatment)
meta_df$Replication <- as.character(meta_df$Replication)

# Lock Treatment levels
meta_df$Treatment <- factor(meta_df$Treatment, levels = trt_levels)

# species wide
sp_df <- df_dat[, sp_cols, drop = FALSE]
colnames(sp_df) <- species_info$Species_Latin

df2 <- cbind(meta_df, sp_df)

# ----------------------------
# 5) Wide -> Long (tidy)
# ----------------------------
df_long <- pivot_longer(
  df2,
  cols = all_of(species_info$Species_Latin),
  names_to  = "Species_Latin",
  values_to = "GrowthRate_raw"
)

# ----------------------------
# 6) Convert values: #NUM!/NA/non-numeric -> 0
# ----------------------------
df_long$GrowthRate_raw <- as.character(df_long$GrowthRate_raw)

bad_vals <- c("#NUM!", "#DIV/0!", "#VALUE!", "#N/A", "NA", "NaN", "")
df_long$GrowthRate_raw[df_long$GrowthRate_raw %in% bad_vals] <- NA

df_long$GrowthRate <- suppressWarnings(as.numeric(df_long$GrowthRate_raw))
df_long$GrowthRate[is.na(df_long$GrowthRate)] <- 0

# ----------------------------
# 7) Merge species info (add CN + Latin2 + Phylum)
# ----------------------------
df_long <- merge(df_long, species_info, by = "Species_Latin", all.x = TRUE)

# Final tidy table as requested
df_tidy <- df_long[, c("Treatment","Replication",
                       "Phylum_CN","Phylum_Latin",
                       "Species_CN","Species_Latin","Species_Latin2",
                       "GrowthRate")]

write.xlsx(df_tidy, "../Output_Data/growthrate_tidy_long.xlsx", overwrite = TRUE)

# ----------------------------
# 8) Summary: mean + sd (Treatment × Species)
# ----------------------------
sum_ts <- ddply(df_tidy,
                .(Treatment, Phylum_Latin, Species_CN, Species_Latin, Species_Latin2),
                summarise,
                mu_mean = mean(GrowthRate),
                mu_sd   = sd(GrowthRate))   

# Keep Treatment order
sum_ts$Treatment <- factor(sum_ts$Treatment, levels = trt_levels)

write.xlsx(sum_ts, "../Output_Data/growthrate_summary_all.xlsx", overwrite = TRUE)

# ----------------------------
# 9) Top 10 per treatment (by mean)
# ----------------------------
sum_ts <- sum_ts %>%
  group_by(Treatment) %>%
  arrange(Treatment, desc(mu_mean)) %>%
  mutate(rank_in_trt = row_number()) %>%
  ungroup()

sum_top10 <- sum_ts[sum_ts$rank_in_trt <= 10, ]
write.xlsx(sum_top10, "../Output_Data/growthrate_summary_Top10.xlsx", overwrite = TRUE)

# ----------------------------
# 10) Plot settings
# ----------------------------
# Colors for Latin phyla (edit if you want)
phylum_cols_latin <- c(
  "Cyanophyta"        = "#7EB6D8",
  "Chlorophyta"       = "#A8D98C",
  "Bacillariophyta"   = "#F1C40F",
  "Cryptophyta"       = "grey70",
  "Dinophyta"         = "#E84C3D",
  "Euglenophyta"      = "#F2A7D1",
  "Chrysophyta"       = "#D9B44A"
)

# Treatments present, strictly in your desired order
trts <- trt_levels[trt_levels %in% unique(sum_top10$Treatment)]

# Panel titles: (A) 0N0P, (B) ...
panel_letters <- LETTERS[seq_along(trts)]
panel_titles  <- paste0("(", panel_letters, ") ", trts)
names(panel_titles) <- trts

dir.create("../Output_Figures", showWarnings = FALSE, recursive = TRUE)

plist <- list()

for (tt in trts) {
  dd <- sum_top10[sum_top10$Treatment == tt, ]
  dd <- dd[order(dd$mu_mean, decreasing = TRUE), ]
  
  # lock x order within panel using Latin2
  dd$Species_Latin2 <- factor(dd$Species_Latin2, levels = dd$Species_Latin2)
  
  p <- ggplot(dd, aes(x = Species_Latin2, y = mu_mean, fill = Phylum_Latin)) +
    geom_col(width = 0.75, color = "black", linewidth = 0.3) +
    geom_errorbar(aes(ymin = mu_mean, ymax = mu_mean + mu_sd),
                  width = 0.2, linewidth = 0.6) +
    scale_fill_manual(values = phylum_cols_latin, drop = FALSE) +
    scale_y_continuous(limits = c(0, 1.5), expand = c(0, 0)) +
    theme_classic(base_size = 18, base_family = "sans") +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"),
      legend.position = "none",
      # 关键：把每个子图的外边距压到最小
      plot.margin = margin(2, 2, 2, 2)
    ) +
    labs(
      x = NULL,
      y = expression(mu~(d^{-1})),
      fill = NULL
    ) +
    # 关键：标题“画在图里”，不占外部空间（右上角）
    annotate("text",
             x = Inf, y = 1.5,                 # y用上限，保证贴近顶部
             label = panel_titles[[tt]],
             hjust = 1.05, vjust = 1.2,        # 微调位置（越大越往里）
             size = 4.6)                       # 你可改 4.0~5.0
  plist[[as.character(tt)]] <- p
}

# ----------------------------
# 11) Combine with ONE legend (top/bottom)
# ----------------------------
p_all <- wrap_plots(plist[as.character(trts)], ncol = 2) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",  # <- change to "bottom" if you prefer
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.title = element_blank()
  )

print(p_all)

ggsave("../Output_Figures/SpeciesGrowthRate_Top10_byTreatment.jpg",
       p_all, width = 10, height = 12)

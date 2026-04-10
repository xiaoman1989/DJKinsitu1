## 加载必要的包
library(readxl)    # 读 Excel
library(ggplot2)   # 作图
library(dplyr)     # 数据处理

## 1. 读取数据 ----------------------------------------------------------
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

df <- read_excel("../Input_Data/NH4_POx_cyano.xlsx", sheet = 1)
df <- as.data.frame(df)

# Treatment 设为字符
df$Treatment <- as.character(df$Treatment)

# 按 Treatment 拆出 N 组和 P 组
df <- df %>%
  mutate(
    N_group = case_when(
      grepl("0N", Treatment, ignore.case = TRUE) ~ "0N",
      grepl("2N", Treatment, ignore.case = TRUE) ~ "2N",
      TRUE ~ NA_character_
    ),
    P_group = case_when(
      grepl("0.05P", Treatment, ignore.case = TRUE) ~ "0.05P",
      grepl("0.1P",  Treatment, ignore.case = TRUE) ~ "0.1P",
      grepl("0.2P",  Treatment, ignore.case = TRUE) ~ "0.2P",
      grepl("0P",    Treatment, ignore.case = TRUE) ~ "0P",
      TRUE ~ NA_character_
    )
  )

# 组合成完整 treatment（用于单一 legend）
df <- df %>%
  mutate(Treatment2 = paste0(N_group, P_group))

# 设定顺序
df$Treatment2 <- factor(
  df$Treatment2,
  levels = c("0N0P", "0N0.05P", "0N0.1P", "0N0.2P",
             "2N0P", "2N0.05P", "2N0.1P", "2N0.2P")
)

## 2. 定义函数：拟合二次曲线并返回可解析的 R² 和 P 标签 ---------------
fit_label_quadratic <- function(data, x_var, y_var) {
  x <- as.numeric(data[[x_var]])
  y <- as.numeric(data[[y_var]])
  
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  
  if (length(x) < 3) {
    return("atop(italic(R)^2 == NA, italic(P) == NA)")
  }
  
  mod <- lm(y ~ poly(x, 2, raw = TRUE))
  sm  <- summary(mod)
  
  r2 <- sm$r.squared
  fstat <- sm$fstatistic
  p_overall <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
  
  # P 的表达式
  if (p_overall < 0.01) {
    p_txt <- "italic(P) < 0.01"
  } else if (p_overall < 0.05) {
    p_txt <- "italic(P) < 0.05"
  } else {
    p_txt <- paste0("italic(P) == ", format(round(p_overall, 2), nsmall = 2))
  }
  
  # R² 的表达式
  r_txt <- paste0("italic(R)^2 == ", format(round(r2, 2), nsmall = 2))
  
  # 两行显示
  label_txt <- paste0("atop(", r_txt, ", ", p_txt, ")")
  
  return(label_txt)
}

## 3. 手动设置颜色和形状 ------------------------------------------------
# 保持原来逻辑：两种颜色（N），四种形状（P）
treat_cols <- c(
  "0N0P"     = "black",
  "0N0.05P"  = "black",
  "0N0.1P"   = "black",
  "0N0.2P"   = "black",
  "2N0P"     = "red",
  "2N0.05P"  = "red",
  "2N0.1P"   = "red",
  "2N0.2P"   = "red"
)

treat_shapes <- c(
  "0N0P"     = 16,
  "0N0.05P"  = 17,
  "0N0.1P"   = 15,
  "0N0.2P"   = 18,
  "2N0P"     = 16,
  "2N0.05P"  = 17,
  "2N0.1P"   = 15,
  "2N0.2P"   = 18
)

## 4. 图 1：x = NH4N_PO4molar, y = cyano_cells_per -------------------
label_cells <- fit_label_quadratic(
  df,
  x_var = "NH4N_PO4molar",
  y_var = "cyano_cells_per"
)

p1 <- ggplot(df, aes(x = NH4N_PO4molar,
                     y = cyano_cells_per,
                     color = Treatment2,
                     shape = Treatment2)) +
  geom_point(size = 3) +
  
  # 二次拟合 + 90% 区间阴影
  stat_smooth(
    aes(x = NH4N_PO4molar, y = cyano_cells_per),
    method = "lm",
    formula = y ~ poly(x, 2, raw = TRUE),
    se = TRUE,
    level = 0.90,
    color = "black",
    fill = "grey70",
    alpha = 0.4,
    inherit.aes = FALSE
  ) +
  
  annotate("text",
           x = Inf, y = Inf,
           label = label_cells,
           hjust = 1.1, vjust = 1.5,
           size = 4,
           parse = TRUE) +
  
  scale_color_manual(values = treat_cols) +
  scale_shape_manual(values = treat_shapes) +
  
  labs(
    x = expression(NH[4]*"-N : "*PO[4]*"-P molar ratio"),
    y = "Cyanobacteria (% of total cells)",
    color = NULL,
    shape = NULL
  ) +
  
  ylim(0, 100) +
  theme_classic() +
  
  guides(
    color = guide_legend(
      nrow = 4,
      byrow = TRUE,
      override.aes = list(size = 3)
    ),
    shape = guide_legend(
      nrow = 4,
      byrow = TRUE,
      override.aes = list(size = 3)
    )
  ) +
  
  theme(
    legend.position   = c(0.22, 0.22),
    legend.box        = "vertical",
    legend.direction  = "vertical",
    legend.background = element_blank(),
    text              = element_text(size = 16),
    axis.title        = element_text(size = 16),
    axis.text         = element_text(size = 16),
    legend.text       = element_text(size = 14)
  )

## 5. 图 2：x = NH4N_PO4molar, y = cyano_biomass_per ----------------
label_biomass <- fit_label_quadratic(
  df,
  x_var = "NH4N_PO4molar",
  y_var = "cyano_biomass_per"
)

p2 <- ggplot(df, aes(x = NH4N_PO4molar,
                     y = cyano_biomass_per,
                     color = Treatment2,
                     shape = Treatment2)) +
  geom_point(size = 3) +
  
  stat_smooth(
    aes(x = NH4N_PO4molar, y = cyano_biomass_per),
    method = "lm",
    formula = y ~ poly(x, 2, raw = TRUE),
    se = TRUE,
    level = 0.90,
    color = "black",
    fill = "grey70",
    alpha = 0.4,
    inherit.aes = FALSE
  ) +
  
  annotate("text",
           x = Inf, y = Inf,
           label = label_biomass,
           hjust = 1.1, vjust = 1.5,
           size = 4,
           parse = TRUE) +
  
  scale_color_manual(values = treat_cols) +
  scale_shape_manual(values = treat_shapes) +
  
  labs(
    x = expression(NH[4]*"-N : "*PO[4]*"-P molar ratio"),
    y = "Cyanobacteria (% of total biomass)",
    color = NULL,
    shape = NULL
  ) +
  
  ylim(0, 100) +
  theme_classic() +
  
  guides(
    color = guide_legend(
      nrow = 4,
      byrow = TRUE,
      override.aes = list(size = 3)
    ),
    shape = guide_legend(
      nrow = 4,
      byrow = TRUE,
      override.aes = list(size = 3)
    )
  ) +
  
  theme(
    legend.position   = "none",
    legend.box        = "vertical",
    legend.direction  = "vertical",
    legend.background = element_blank(),
    text              = element_text(size = 16),
    axis.title        = element_text(size = 16),
    axis.text         = element_text(size = 16),
    legend.text       = element_text(size = 14)
  )

## 6. 显示图像 ---------------------------------------------------------
print(p1)
print(p2)

## 7. 保存图 -----------------------------------------------------------
ggsave("../Output_Figures/cyano_cells_vs_ratio.jpg",
       p1, width = 6, height = 4, dpi = 300)

ggsave("../Output_Figures/cyano_biomass_vs_ratio.jpg",
       p2, width = 6, height = 4, dpi = 300)
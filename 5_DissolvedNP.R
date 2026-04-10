################################################################################
## 0) Packages + path
################################################################################
pkgs <- c("plyr", "dplyr", "ggplot2", "patchwork")
to_install <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if(length(to_install) > 0) install.packages(to_install)
invisible(lapply(pkgs, library, character.only = TRUE))

dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

################################################################################
## 1) Read data + helper
################################################################################
dat <- read.csv("../Input_Data/DNDP.csv", stringsAsFactors = FALSE)

to_num <- function(x){
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub(",", "", x)
  x <- gsub("<", "", x)
  suppressWarnings(as.numeric(x))
}

################################################################################
## 2) Clean + parse Treatment (Nlevel / Plevel)
################################################################################
dat$Treatment <- trimws(as.character(dat$Treatment))
dat$Day       <- to_num(dat$Day)
dat$NO3N_mg_L  <- to_num(dat$NO3N_mg_L)
dat$NO2N_mg_L  <- to_num(dat$NO2N_mg_L)
dat$PO4P_mg_L  <- to_num(dat$PO4P_mg_L)

Pval_chr <- sub("^.*N", "", dat$Treatment)
Pval_chr <- sub("P.*$", "", Pval_chr)
Pval     <- to_num(Pval_chr)

dat2 <- dat %>%
  mutate(
    Nlevel = ifelse(grepl("^0N", Treatment), "0N",
                    ifelse(grepl("^2N", Treatment), "2N", NA)),
    Pval   = Pval,
    Plevel = case_when(
      abs(Pval - 0.00) < 1e-9 ~ "0P",
      abs(Pval - 0.05) < 1e-9 ~ "0.05P",
      abs(Pval - 0.10) < 1e-9 ~ "0.1P",
      abs(Pval - 0.20) < 1e-9 ~ "0.2P",
      TRUE ~ paste0(Pval, "P")
    ),
    NOx_mg_L = NO3N_mg_L + NO2N_mg_L
  ) %>%
  mutate(
    Nlevel = factor(Nlevel, levels = c("0N","2N")),
    Plevel = factor(Plevel, levels = c("0P","0.05P","0.1P","0.2P"))
  )

################################################################################
## 3) Summaries
################################################################################
sum_day <- ddply(dat2, .(Nlevel, Plevel, Day), summarise,
                 NOx_mean = mean(NOx_mg_L, na.rm = TRUE),
                 NOx_sd   = sd(NOx_mg_L,   na.rm = TRUE))

sum_PO4 <- ddply(dat2, .(Plevel, Nlevel, Day), summarise,
                 PO4_mean = mean(PO4P_mg_L, na.rm = TRUE),
                 PO4_sd   = sd(PO4P_mg_L,   na.rm = TRUE))

################################################################################
## 4) Styles
################################################################################
cols_P <- c("0P"="black", "0.05P"="red3", "0.1P"="dodgerblue3", "0.2P"="seagreen4")
pch_P  <- c("0P"=15, "0.05P"=16, "0.1P"=17, "0.2P"=25)

cols_N <- c("0N"="black", "2N"="red3")
shp_N  <- c("0N"=15, "2N"=16)
lty_N  <- c("0N"=1,  "2N"=2)

################################################################################
## 5) NOx (bottom)
################################################################################
levP <- levels(sum_day$Plevel)

pB_base <- ggplot(sum_day, aes(x = Day, y = NOx_mean,
                               color = Plevel, shape = Plevel, group = Plevel)) +
  geom_errorbar(aes(ymin = pmax(0, NOx_mean - NOx_sd), ymax = NOx_mean + NOx_sd),
                width = 0.15, linewidth = 0.5) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3.5, fill = "white") +
  scale_color_manual(values = cols_P, breaks = levP, drop = FALSE) +
  scale_shape_manual(values = pch_P,  breaks = levP, drop = FALSE) +
  scale_x_continuous(breaks = c(0,2,4,6), limits = c(-0.2, 6.2)) +
  coord_cartesian(ylim = c(0, 3.2)) +
  labs(x = "Day", y = expression(NOx-N~(mg~L^{-1}))) +
  guides(color = guide_legend(title = NULL),
         shape = guide_legend(title = NULL)) +
  theme_bw(base_size = 18 , base_family = "sans") +
  theme(
    panel.grid = element_blank(),
    strip.background = element_rect(fill="white", colour="black"),
    strip.text = element_text(size = 14)
  )

pB_0N <- (pB_base %+% subset(sum_day, Nlevel == "0N")) +
  facet_wrap(~Nlevel, nrow = 1) +
  theme(legend.position = "none")

pB_2N <- (pB_base %+% subset(sum_day, Nlevel == "2N")) +
  facet_wrap(~Nlevel, nrow = 1) +
  labs(y = NULL) +
  theme(
    legend.position = "none",
    axis.title.y = element_blank(),
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank()
  )

################################################################################
## 6) PO4 (top) + slopes text like screenshot
################################################################################
pd <- position_dodge(width = 0.18)

pA <- ggplot(sum_PO4, aes(x = Day, y = PO4_mean,
                          color = Nlevel, shape = Nlevel, linetype = Nlevel,
                          group = Nlevel)) +
  geom_errorbar(aes(ymin = pmax(0, PO4_mean - PO4_sd), ymax = PO4_mean + PO4_sd),
                width = 0.15, linewidth = 0.5, position = pd) +
  geom_line(linewidth = 0.9, position = pd) +
  geom_point(size = 3, position = pd) +
  facet_wrap(~Plevel, nrow = 1) +
  scale_color_manual(values = cols_N) +
  scale_shape_manual(values = shp_N) +
  scale_linetype_manual(values = lty_N) +
  scale_x_continuous(breaks = c(0,2,4,6), limits = c(-0.2, 6.2)) +
  labs(x = NULL, y = expression(PO[4]-P~(mg~L^{-1}))) +
  guides(color = guide_legend(title = NULL),
         shape = guide_legend(title = NULL),
         linetype = guide_legend(title = NULL)) +
  theme_bw(base_size = 18 , base_family = "sans") +
  theme(
    panel.grid = element_blank(),
    strip.background = element_rect(fill="white", colour="black"),
    strip.text = element_text(size = 14)
  )

# ---- slopes + label positions ----
P_levels <- levels(sum_PO4$Plevel)
P_first3 <- P_levels[1:3]
P_last   <- P_levels[4]

y_on_seg <- function(d1, y1, d2, y2, x0){
  y1 + (y2 - y1) * (x0 - d1) / (d2 - d1)
}

sl_02 <- ddply(sum_PO4, .(Plevel, Nlevel), function(d){
  y0 <- d$PO4_mean[d$Day == 0]
  y2 <- d$PO4_mean[d$Day == 2]
  data.frame(seg="0-2", slope=(y2 - y0)/2, y1=y0, y2=y2)
})

sl_24_last <- ddply(subset(sum_PO4, Plevel == P_last), .(Plevel, Nlevel), function(d){
  y2 <- d$PO4_mean[d$Day == 2]
  y4 <- d$PO4_mean[d$Day == 4]
  data.frame(seg="2-4", slope=(y4 - y2)/2, y1=y2, y2=y4)
})

lab_all <- rbind(sl_02, sl_24_last)

# facet y-range for offsets
yr <- ddply(sum_PO4, .(Plevel), summarise,
            y_min = min(PO4_mean, na.rm=TRUE),
            y_max = max(PO4_mean, na.rm=TRUE))
yr$dy <- yr$y_max - yr$y_min
yr$dy[is.na(yr$dy) | yr$dy==0] <- 0.01
lab_all <- merge(lab_all, yr[,c("Plevel","y_min","y_max","dy")], by="Plevel", all.x=TRUE)

# assign k labels
lab_all$k <- NA_character_
lab_all$k[lab_all$Plevel %in% P_first3 & lab_all$seg=="0-2" & lab_all$Nlevel=="0N"] <- "k1"
lab_all$k[lab_all$Plevel %in% P_first3 & lab_all$seg=="0-2" & lab_all$Nlevel=="2N"] <- "k2"

lab_all$k[lab_all$Plevel==P_last & lab_all$seg=="0-2" & lab_all$Nlevel=="0N"] <- "k1"
lab_all$k[lab_all$Plevel==P_last & lab_all$seg=="2-4" & lab_all$Nlevel=="0N"] <- "k2"
lab_all$k[lab_all$Plevel==P_last & lab_all$seg=="0-2" & lab_all$Nlevel=="2N"] <- "k3"
lab_all$k[lab_all$Plevel==P_last & lab_all$seg=="2-4" & lab_all$Nlevel=="2N"] <- "k4"
lab_all <- subset(lab_all, !is.na(k))

lab_all$label <- sprintf("%s=%.3f", lab_all$k, lab_all$slope)

# positions
lab_all$x <- NA_real_
lab_all$y <- NA_real_

# first 3 facets: bottom-left like screenshot
idx_first3 <- lab_all$Plevel %in% P_first3

lab_all$x[idx_first3] <- 0.9
# 让文字离开 x 轴：用一个最小绝对偏移量（适用于 dy 很小的分面）
base_off <- 0.03   # mg/L，你可以改成 0.015 或 0.03 看效果
gap_off  <- 0.03   # 两行之间的间距

lab_all$y[idx_first3 & lab_all$Nlevel=="0N"] <- lab_all$y_min[idx_first3 & lab_all$Nlevel=="0N"] + base_off + gap_off
lab_all$y[idx_first3 & lab_all$Nlevel=="2N"] <- lab_all$y_min[idx_first3 & lab_all$Nlevel=="2N"] + base_off
# last facet: beside segments
idx_last <- lab_all$Plevel == P_last
x02 <- 0.3
x24 <- 2.5

# last facet: force 4 labels into a 2-column × 2-row layout (no overlap)
idx_last <- lab_all$Plevel == P_last

# 左右两列：0–2 的标签靠左一点；2–4 的标签靠右一点
x_k1  <- 0.2   # 控制 k1 的左右位置（0–2）
x_k3  <- 0   # 控制 k1 的左右位置（0–2）
x_k2 <- 2.5   # 控制 k2/k4 的左右位置（2–4）
x_k4 <- 1.5  # 控制 k2/k4 的左右位置（2–4）

# 上下两行的高度（用该 facet 的范围 dy 来自适应）
dy_last  <- yr$dy[yr$Plevel == P_last]
ymin_last <- yr$y_min[yr$Plevel == P_last]

# 四行（从上到下），你可以调 0.72/0.58/0.44/0.30
y_k1 <- ymin_last + dy_last
y_k3 <- ymin_last + 0.2 * dy_last

y_k2 <- ymin_last + 0.5 * dy_last
y_k4 <- ymin_last + 0* dy_last

for(i in which(idx_last)){
  if(lab_all$k[i] == "k1"){
    lab_all$x[i] <- x_k1
    lab_all$y[i] <- y_k1
  }
  if(lab_all$k[i] == "k2"){
    lab_all$x[i] <- x_k2
    lab_all$y[i] <- y_k2
  }
  if(lab_all$k[i] == "k3"){
    lab_all$x[i] <- x_k3
    lab_all$y[i] <- y_k3
  }
  if(lab_all$k[i] == "k4"){
    lab_all$x[i] <- x_k4
    lab_all$y[i] <- y_k4
  }
}

# add text to pA
pA <- pA +
  geom_text(
    data = lab_all,
    aes(x = x, y = y, label = label, color = Nlevel),
    inherit.aes = FALSE,
    hjust = 0,
    size  = 6,
    show.legend = FALSE
  )

################################################################################
## 7) Patchwork layout — legends separated
################################################################################
pA_tagged <- pA + labs(tag="(a)") +
  theme(
    legend.position = c(0.01, 0.99),
    legend.justification = c(0,1),
    plot.tag = element_text(size=18),
    plot.tag.position = c(0.01, 0.98)
  )

pB_0N_tagged <- pB_0N + labs(tag="(b)") +
  theme(
    legend.position = c(0.005, 0.99),
    legend.justification = c(0,1),
    plot.tag = element_text(size=18),
    plot.tag.position = c(0.01, 0.98)
  )

row_B <- (plot_spacer() | pB_0N_tagged | pB_2N | plot_spacer()) +
  plot_layout(widths = c(0.5, 0.7, 0.7, 0.7))

final_fig <- (pA_tagged / row_B) &
  theme(
    text = element_text(family = "sans", size = 18),
    axis.title = element_text(size = 18 ),
    axis.text  = element_text(size = 18 ),
    strip.text = element_text(size = 18 ),
    legend.title = element_text(size = 18 ),
    legend.text  = element_text(size = 18 ),
    plot.tag     = element_text(size = 18 )
  )

print(final_fig)

################################################################################
## 8) Export
################################################################################
ggsave("../Output_Figures/Fig_PO4_NOx_patchwork.jpg",
       final_fig, width = 13.0, height = 6.6, dpi = 300)


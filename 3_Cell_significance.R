####
library(dplyr)
library(stringr)
library(openxlsx)
library(plyr)

Cell_tidy <- read.xlsx("../Output_Data/Cell_tidy.xlsx", sheet = 1)

# 去掉 Initial
data <- Cell_tidy %>% filter(Treatment != "Initial")
head(data)

cols1 <- c("Latin_species","Expt_Number", "Treatment","Latin_phylum","Chinese_phylum","Chinese_species",
           "N_add","P_add","Genus_Latin","Morphology")

for(i in cols1){ data[[i]] <- as.factor(data[[i]]) }

cols2 <- c("Tank","Replication","Cells_mL","Biovolume_mm3_L")
for(i in cols2){ data[[i]] <- as.numeric(data[[i]]) }

# IMPORTANT: two-way 要确保 N_add / P_add 是 factor（上面虽然转了，但这里再兜底）
data$N_add <- as.factor(data$N_add)
data$P_add <- as.factor(data$P_add)

summary(data)
data$N_add

################################################################################
# replicate-level totals + richness  (ONE-WAY)
################################################################################
rep_data <- ddply(data, .(Treatment, Replication), summarise,
                 TotalCells = sum(Cells_mL, na.rm = TRUE),
                 TotalBio   = sum(Biovolume_mm3_L, na.rm = TRUE),
                 Richness   = length(unique(Latin_species[!is.na(Cells_mL) & Cells_mL > 0]))
)

rep_data
rep_data$Treatment <- factor(rep_data$Treatment, levels = trt_order)

trt_order <- c("0N0P","0N0.05P","0N0.1P","0N0.2P",
               "2N0P","2N0.05P","2N0.1P","2N0.2P")

################################################################################
###Data transform--based on the model, choose the right way to do data transform
################################################################################
library(MASS)
library(car)
library(multcompView)

# Type III 需要的 contrasts（只影响 Anova(type="III")，不改变你的框架）
options(contrasts = c("contr.sum", "contr.poly"))

################################################################################
# Total cells (ONE-WAY)
bc1 <- boxcox(TotalCells ~ Treatment, data=rep_data, lambda = seq(-1, 1, by=0.05))
lambda1 <- bc1$x[which.max(bc1$y)]
lambda1

rep_data$TotalCells_bc <- bcPower(rep_data$TotalCells, lambda1)
leveneTest(TotalCells_bc ~ Treatment, data = rep_data)
fit1_cells <- aov(TotalCells_bc ~ Treatment, data = rep_data)
shapiro.test(residuals(fit1_cells))

tuk_cells <- TukeyHSD(fit1_cells)
tuk_cells

pvals_cells <- tuk_cells$Treatment[, "p adj"]
letters_cells <- multcompLetters(pvals_cells)   # <<< 修正：原来写成 pvals
letters_cells_sorted <- letters_cells$Letters[match(trt_order, names(letters_cells$Letters))]
letters_cells_sorted

################################################################################
# Total biovolume (ONE-WAY)
bc2 <- boxcox(TotalBio ~ Treatment, data=rep_data, lambda = seq(-1, 1, by=0.05))
lambda2 <- bc2$x[which.max(bc2$y)]
lambda2

rep_data$TotalBio_bc <- bcPower(rep_data$TotalBio, lambda2)
leveneTest(TotalBio_bc ~ Treatment, data = rep_data)
fit1_bio <- aov(TotalBio_bc ~ Treatment, data = rep_data)
shapiro.test(residuals(fit1_bio))

tuk_bio <- TukeyHSD(fit1_bio)
tuk_bio

pvals_bio <- tuk_bio$Treatment[, "p adj"]
letters_bio <- multcompLetters(pvals_bio)
letters_bio_sorted   <- letters_bio$Letters[match(trt_order, names(letters_bio$Letters))]
letters_bio_sorted

################################################################################
# Richness (ONE-WAY)
bc3 <- boxcox(Richness ~ Treatment, data=rep_data, lambda = seq(-1, 1, by=0.05))
lambda3 <- bc3$x[which.max(bc3$y)]
lambda3

rep_data$Richness_bc <- bcPower(rep_data$Richness, lambda3)

leveneTest(Richness_bc ~ Treatment, data = rep_data)
fit1_rich <- aov(Richness_bc ~ Treatment, data = rep_data)
shapiro.test(residuals(fit1_rich))

tuk_rich <- TukeyHSD(fit1_rich)
tuk_rich

pvals_rich <- tuk_rich$Treatment[, "p adj"]
letters_rich <- multcompLetters(pvals_rich)
letters_rich_sorted  <- letters_rich$Letters[match(trt_order, names(letters_rich$Letters))]
letters_rich_sorted

################################################################################
################################################################################
# replicate-level totals + richness  (TWO-WAY: N_add * P_add)
int_order <-c("0N:0P","0N:0.05P","0N:0.1P","0N:0.2P",
              "2N:0P","2N:0.05P","2N:0.1P","2N:0.2P")

rep_data2 <- ddply(data, .(N_add, P_add, Replication), summarise,
                  TotalCells = sum(Cells_mL, na.rm = TRUE),
                  sd_Cells   = NA_real_,   # 同理：避免误读
                  TotalBio   = sum(Biovolume_mm3_L, na.rm = TRUE),
                  sd_Bio     = NA_real_,
                  Richness   = length(unique(Latin_species[!is.na(Cells_mL) & Cells_mL > 0]))
)

rep_data2$N_add <- as.factor(rep_data2$N_add)   # 若你的水平就是0/2
rep_data2$P_add <- as.factor(rep_data2$P_add)

# 强制 factor（避免被当成 numeric，且保证交互项水平一致）
rep_data2$N_add <- as.factor(rep_data2$N_add)
rep_data2$P_add <- as.factor(rep_data2$P_add)
rep_data2

################################################################################
# Total cells (TWO-WAY)
bc1 <- boxcox(TotalCells ~ N_add * P_add, data=rep_data2, lambda = seq(-1, 1, by=0.05))
lambda1 <- bc1$x[which.max(bc1$y)]
lambda1 
rep_data2$TotalCells_bc <- bcPower(rep_data2$TotalCells, lambda1)
leveneTest(TotalCells_bc ~ N_add * P_add, data = rep_data2)
fit1_cells <- aov(TotalCells_bc ~ N_add * P_add, data = rep_data2)
shapiro.test(residuals(fit1_cells)) 
tuk_cells <- TukeyHSD(fit1_cells)
tuk_cells
pvals_cells <- tuk_cells$'N_add:P_add'[, "p adj"]
letters_cells <- multcompLetters(pvals_cells)
letters_cells_sorted <- letters_cells$Letters[match(int_order, names(letters_cells$Letters))]
letters_cells_sorted 
fit_anova <- Anova(fit1_cells, type = "III") 
print(fit_anova)

################################################################################
# Total biovolume (TWO-WAY)
bc2 <- boxcox(TotalBio ~ N_add * P_add, data=rep_data2, lambda = seq(-1, 1, by=0.05))
lambda2 <- bc2$x[which.max(bc2$y)]
lambda2

rep_data2$TotalBio_bc <- bcPower(rep_data2$TotalBio, lambda2)
leveneTest(TotalBio_bc ~ N_add * P_add, data = rep_data2)
fit1_bio <- aov(TotalBio_bc ~ N_add * P_add, data = rep_data2)
shapiro.test(residuals(fit1_bio))

tuk_bio <- TukeyHSD(fit1_bio)
tuk_bio

pvals_bio <- tuk_bio$`N_add:P_add`[, "p adj"]
letters_bio <- multcompLetters(pvals_bio)
letters_bio_sorted <- letters_bio$Letters[ match(int_order, names(letters_bio$Letters)) ]
letters_bio_sorted

fit_anova <- Anova(fit1_bio, type = "III")
print(fit_anova)

################################################################################
# Richness (TWO-WAY)
bc3 <- boxcox(Richness ~ N_add * P_add, data=rep_data2, lambda = seq(-1, 1, by=0.05))
lambda3 <- bc3$x[which.max(bc3$y)]
lambda3

rep_data2$Richness_bc <- bcPower(rep_data2$Richness, lambda3)
leveneTest(Richness_bc ~ N_add * P_add, data = rep_data2)
fit1_rich <- aov(Richness_bc ~ N_add * P_add, data = rep_data2)
shapiro.test(residuals(fit1_rich))

tuk_rich <- TukeyHSD(fit1_rich)
tuk_rich

pvals_rich <- tuk_rich$`N_add:P_add`[, "p adj"]
letters_rich <- multcompLetters(pvals_rich)
letters_rich_sorted <- letters_rich$Letters[ match(int_order, names(letters_rich$Letters)) ] 
letters_rich_sorted

fit_anova <- Anova(fit1_rich, type = "III")
print(fit_anova)

################################################################################
# Pielou's eveness index

################################################################################
# Diversity indices (replicate-level): S, N, Margalef, Shannon, Pielou
################################################################################
library(dplyr)

df <- Cell_tidy
df <- as.data.frame(df)
df$Treatment <- as.factor(df$Treatment)

# ----------------------------
# 0) 过滤：只保留 Cells_mL > 0 且非 NA
# ----------------------------
df1 <- df[!is.na(df$Cells_mL) & df$Cells_mL > 0, ]

# ----------------------------
# 1) 物种层面汇总：Treatment × Replication × Latin_species
#    Cells_sp = sum(Cells_mL)
# ----------------------------
df_sp <- dplyr::summarise(
  dplyr::group_by(df1, Treatment, Replication, Latin_species),
  Cells_sp = sum(Cells_mL, na.rm = TRUE),
  .groups = "drop"
)

# ----------------------------
# 2) replicate 层面：Treatment × Replication
#    N = sum(Cells_sp)
#    S = 物种数
# ----------------------------
# 2.1 N 和 S
div_rep_trt <- dplyr::summarise(
  dplyr::group_by(df_sp, Treatment, Replication),
  N = sum(Cells_sp, na.rm = TRUE),
  S = dplyr::n_distinct(Latin_species),
  .groups = "drop"
)

# ----------------------------
# 2.2 Shannon：需要 p_i = Cells_sp / sum(Cells_sp)
#     用 left_join 把 N 合并回 df_sp，然后逐组算 -sum(p*log(p))
# ----------------------------
df_sp2 <- dplyr::left_join(df_sp, div_rep_trt[, c("Treatment","Replication","N")],
                           by = c("Treatment","Replication"))

# 计算每行 p*log(p)
df_sp2$plogp <- (df_sp2$Cells_sp / df_sp2$N) * log(df_sp2$Cells_sp / df_sp2$N)

shannon_df <- dplyr::summarise(
  dplyr::group_by(df_sp2, Treatment, Replication),
  Shannon = -sum(plogp, na.rm = TRUE),
  .groups = "drop"
)

# 合并 Shannon 回 div_rep_trt
div_rep_trt <- dplyr::left_join(div_rep_trt, shannon_df, by = c("Treatment","Replication"))

# ----------------------------
# 3) Margalef & Pielou
# ----------------------------
div_rep_trt$Margalef <- ifelse(!is.na(div_rep_trt$N) & div_rep_trt$N > 0 &
                                 !is.na(div_rep_trt$S) & div_rep_trt$S > 1,
                               (div_rep_trt$S - 1) / log(div_rep_trt$N),
                               NA_real_)

div_rep_trt$Pielou <- ifelse(!is.na(div_rep_trt$S) & div_rep_trt$S > 1 &
                               !is.na(div_rep_trt$Shannon),
                             div_rep_trt$Shannon / log(div_rep_trt$S),
                             NA_real_)
div_rep_trt <- as.data.frame(div_rep_trt)
div_rep_trt

div_rep_trt2 <- div_rep_trt %>% filter(Treatment != "Initial")
head(div_rep_trt2)
################################################################################
### pielou's
leveneTest(Pielou ~ Treatment, data = div_rep_trt2)
fit1_Pielou <- aov(Pielou ~ Treatment, data = div_rep_trt2)
shapiro.test(residuals(fit1_Pielou))

tuk_Pielou <- TukeyHSD(fit1_Pielou)
tuk_Pielou

pvals_Pielou <- tuk_Pielou$Treatment[, "p adj"]
letters_Pielou <- multcompLetters(pvals_Pielou)
letters_Pielou <- letters_Pielou$Letters[match(trt_order, names(letters_Pielou$Letters))]
letters_Pielou


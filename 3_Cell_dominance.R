################################################################################
# Genus-level McNaughton dominance (TRUE only)
################################################################################
library(openxlsx)
library(dplyr)
library(plyr)
library(tidyr)
library(ggplot2)
library(ggforce)
library(scales)

Cell_tidy <- read.xlsx("../Output_Data/Cell_tidy.xlsx", sheet = 1)
data <- Cell_tidy
data$Treatment   <- as.factor(data$Treatment)
data$Replication <- as.factor(data$Replication)
data$Genus_Latin <- as.factor(data$Genus_Latin)
data$Cells_mL    <- as.numeric(data$Cells_mL)
data$Cells_mL[is.na(data$Cells_mL)] <- 0

################################################################################
# 基础信息
################################################################################
trt_order <- c("Initial","0N0P","0N0.05P","0N0.1P","0N0.2P",
               "2N0P","2N0.05P","2N0.1P","2N0.2P")

trt_header <- c("Initial sample","0N0P","0N0.05P","0N0.1P","0N0.2P",
                "2N0P","2N0.05P","2N0.1P","2N0.2P")

tax_info <- unique(data[, c("Genus_Latin","Latin_phylum")])

# use your manuscript phylum order here (edit if needed)
phylum_order <- c( "Bacillariophyta","Chlorophyta","Cyanophyta",
                   "Cryptophyta", "Dinophyta", "Euglenophyta")

################################################################################
# 方法 A
################################################################################
result_A <- data.frame()
for(trt in unique(data$Treatment)){
  
  sub_trt <- data[data$Treatment == trt, ]
  reps <- unique(sub_trt$Replication)
  R <- length(reps)
  
  for(g in unique(sub_trt$Genus_Latin)){
    
    rel_vec <- c()
    occ <- 0
    
    for(r in reps){
      sub_rep <- sub_trt[sub_trt$Replication == r, ]
      N_r  <- sum(sub_rep$Cells_mL)
      ni_r <- sum(sub_rep$Cells_mL[sub_rep$Genus_Latin == g])
      
      if(ni_r > 0) occ <- occ + 1
      
      if(N_r > 0){
        rel_vec <- c(rel_vec, ni_r / N_r)
      } else {
        rel_vec <- c(rel_vec, 0)
      }
    }
    
    Y <- mean(rel_vec) * (occ / R)
    
    if(Y > 0.02){
      result_A <- rbind(result_A,
                        data.frame(Treatment = as.character(trt),
                                   Genus = as.character(g),
                                   Y_A = Y))
    }
  }
}

result_A <- merge(result_A, tax_info,
                  by.x = "Genus",
                  by.y = "Genus_Latin",
                  all.x = TRUE)

################################################################################
# 方法 B
################################################################################
result_B <- data.frame()

for(trt in unique(data$Treatment)){
  
  sub_trt <- data[data$Treatment == trt, ]
  reps <- unique(sub_trt$Replication)
  R <- length(reps)
  
  N_total <- sum(sub_trt$Cells_mL)
  
  for(g in unique(sub_trt$Genus_Latin)){
    
    ni_total <- sum(sub_trt$Cells_mL[sub_trt$Genus_Latin == g])
    
    occ <- length(unique(sub_trt$Replication[
      sub_trt$Genus_Latin == g & sub_trt$Cells_mL > 0
    ]))
    
    if(N_total > 0){
      Y <- (ni_total / N_total) * (occ / R)
      
    } else {
      Y <- 0
    }
    
    if(Y > 0.02){
      result_B <- rbind(result_B,
                        data.frame(Treatment = as.character(trt),
                                   Genus = as.character(g),
                                   Y_B = Y))
    }
  }
}

result_B <- merge(result_B, tax_info,
                  by.x = "Genus",
                  by.y = "Genus_Latin",
                  all.x = TRUE)

################################################################################
################################################################################
make_wide <- function(df, value_col){
  
  wide <- reshape(df[, c("Latin_phylum","Genus","Treatment", value_col)],
                  idvar = c("Latin_phylum","Genus"),
                  timevar = "Treatment",
                  direction = "wide")
  
  names(wide) <- gsub(paste0("^", value_col, "\\."), "", names(wide))
  
  for(t in trt_order){
    if(!(t %in% names(wide))){
      wide[[t]] <- NA
    }
  }
  
  wide <- wide[, c("Latin_phylum","Genus", trt_order)]
  names(wide) <- c("Phylum","Genus", trt_header)
  
  return(wide)
}

wide_A <- make_wide(result_A, "Y_A")
wide_B <- make_wide(result_B, "Y_B")
wide_A[, 3:ncol(wide_A)] <- round(wide_A[, 3:ncol(wide_A)], 3)
wide_B[, 3:ncol(wide_B)] <- round(wide_B[, 3:ncol(wide_B)], 3)

# 把 Phylum 设为因子，并指定顺序
wide_A$Phylum <- factor(wide_A$Phylum, levels = phylum_order)
wide_B$Phylum <- factor(wide_B$Phylum, levels = phylum_order)

# 先按 Phylum 排，再按 Genus 排
wide_A <- wide_A[order(wide_A$Phylum, wide_A$Genus), ]
wide_B <- wide_B[order(wide_B$Phylum, wide_B$Genus), ]

# 转回字符（防止Excel写出因子水平）
wide_A$Phylum <- as.character(wide_A$Phylum)
wide_B$Phylum <- as.character(wide_B$Phylum)

################################################################################
################################################################################

write.xlsx(list(
  Method_A_TRUE = wide_A, Method_B_TRUE = wide_B),
  file = "../Output_Data/Genus_Dominance_TRUE_only.xlsx",
  overwrite = TRUE)

################################################################################
################################################################################
################################################################################
# Species-level McNaughton dominance (Cells_mL)
# Output format: Phylum | Genus | Initial sample | 0N0P | ... | 2N0.2P
# Values are Y (rounded to 3 decimals), only keep Y > 0.02
################################################################################
Cell_tidy <- read.xlsx("../Output_Data/Cell_tidy.xlsx", sheet = 1)
data <- Cell_tidy
data$Treatment      <- as.factor(data$Treatment)
data$Replication    <- as.factor(data$Replication)
data$Latin_species  <- as.factor(data$Latin_species)
data$Genus_Latin    <- as.factor(data$Genus_Latin)
data$Latin_phylum   <- as.factor(data$Latin_phylum)

data$Cells_mL <- as.numeric(data$Cells_mL)
data$Cells_mL[is.na(data$Cells_mL)] <- 0

## optional: remove blank species names
data <- data[!is.na(data$Latin_species) & as.character(data$Latin_species) != "", ]

## ================== 3) Tax info (Species -> Phylum, Genus) ==================
tax_sp <- unique(data[, c("Latin_species","Latin_phylum","Genus_Latin")])

## ================== 4) Method A (species): mean within-replicate proportion * fi ==================
trt_list <- unique(data$Treatment)

resA_sp <- data.frame()
for(trt in trt_list){
  sub_trt <- data[data$Treatment == trt, ]
  if(nrow(sub_trt) == 0) next
  reps <- unique(sub_trt$Replication)
  R <- length(reps)
  if(R == 0) next
  sp_list <- unique(sub_trt$Latin_species)
  
  for(sp in sp_list){
    rel_vec <- c()
    occ <- 0
    for(r in reps){
      sub_rep <- sub_trt[sub_trt$Replication == r, ]
      N_r  <- sum(sub_rep$Cells_mL)
      ni_r <- sum(sub_rep$Cells_mL[sub_rep$Latin_species == sp])
      if(ni_r > 0) occ <- occ + 1
      
      if(N_r > 0){
        rel_vec <- c(rel_vec, ni_r / N_r)
      }else{
        rel_vec <- c(rel_vec, 0)
      }
    }
    
    Y <- mean(rel_vec) * (occ / R)
    Y <- round(Y, 3)
    
    if(Y > 0.02){
      resA_sp <- rbind(resA_sp,
                       data.frame(Treatment = as.character(trt),
                                  Latin_species = as.character(sp),
                                  Y_A = Y))
    }
  }
}

resA_sp <- merge(resA_sp, tax_sp, by = "Latin_species", all.x = TRUE)

## ================== 5) Method B (species): pooled proportion within treatment * fi ==================
resB_sp <- data.frame()

for(trt in trt_list){
  
  sub_trt <- data[data$Treatment == trt, ]
  if(nrow(sub_trt) == 0) next
  
  reps <- unique(sub_trt$Replication)
  R <- length(reps)
  if(R == 0) next
  
  N_total <- sum(sub_trt$Cells_mL)
  sp_list <- unique(sub_trt$Latin_species)
  
  for(sp in sp_list){
    
    ni_total <- sum(sub_trt$Cells_mL[sub_trt$Latin_species == sp])
    
    occ <- length(unique(sub_trt$Replication[
      sub_trt$Latin_species == sp & sub_trt$Cells_mL > 0
    ]))
    
    if(N_total > 0){
      Y <- (ni_total / N_total) * (occ / R)
    }else{
      Y <- 0
    }
    
    Y <- round(Y, 3)
    
    if(Y > 0.02){
      resB_sp <- rbind(resB_sp,
                       data.frame(Treatment = as.character(trt),
                                  Latin_species = as.character(sp),
                                  Y_B = Y))
    }
  }
}

resB_sp <- merge(resB_sp, tax_sp, by = "Latin_species", all.x = TRUE)

## ================== 6) Make wide tables (TRUE only) ==================
make_wide_sp <- function(df, value_col){
  
  # reshape needs columns: Phylum, Genus, Species, Treatment, Value
  tmp <- df[, c("Latin_phylum","Genus_Latin","Latin_species","Treatment", value_col)]
  
  wide <- reshape(tmp,
                  idvar = c("Latin_phylum","Genus_Latin","Latin_species"),
                  timevar = "Treatment",
                  direction = "wide")
  
  names(wide) <- gsub(paste0("^", value_col, "\\."), "", names(wide))
  
  for(t in trt_order){
    if(!(t %in% names(wide))){
      wide[[t]] <- NA
    }
  }
  
  wide <- wide[, c("Latin_phylum","Genus_Latin","Latin_species", trt_order)]
  names(wide) <- c("Phylum","Genus","Species", trt_header)
  
  # sort by Phylum order, then Genus, then Species
  wide$Phylum <- factor(wide$Phylum, levels = phylum_order)
  wide <- wide[order(wide$Phylum, wide$Genus, wide$Species), ]
  wide$Phylum <- as.character(wide$Phylum)
  
  # round again just in case
  wide[, 4:ncol(wide)] <- round(wide[, 4:ncol(wide)], 3)
  
  return(wide)
}

wide_A_sp <- make_wide_sp(resA_sp, "Y_A")
wide_B_sp <- make_wide_sp(resB_sp, "Y_B")

## ================== 7) Export ==================
out_file <- "../Output_Data/Species_Dominance_TRUE_only_A_vs_B.xlsx"

write.xlsx(list(
  Method_A_TRUE = wide_A_sp,
  Method_B_TRUE = wide_B_sp
), file = out_file, overwrite = TRUE)

out_file

################################################################################
### according to the dominant species results, select the subset of data for later plots
resB_sp$Genus_Latin   <- as.factor(resB_sp$Genus_Latin)
resB_sp$Treatment     <- as.factor(resB_sp$Treatment)
resB_sp$Latin_phylum  <- as.factor(resB_sp$Latin_phylum)
resB_sp$Latin_species <- as.factor(resB_sp$Latin_species)

dominant_species <- levels(resB_sp$Latin_species)

length(dominant_species)

Cell_tidy_dom_Cyano_species <- Cell_tidy[Cell_tidy$Latin_species %in% dominant_species & Cell_tidy$Latin_phylum =="Cyanophyta", ]

dim(Cell_tidy_dom_Cyano_species)
head(Cell_tidy_dom_Cyano_species)

write.xlsx(Cell_tidy_dom_Cyano_species, "../Output_Data/Cell_tidy_dom_Cyano_species.xlsx")



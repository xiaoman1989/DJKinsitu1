################################################################################
## 0) Packages + paths
################################################################################
library(openxlsx)
library(dplyr)
library(tidyr)
library(plyr)
library(ggplot2)

dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

dir.create("../Output_Data", showWarnings = FALSE, recursive = TRUE)
dir.create("../Output_Figures", showWarnings = FALSE, recursive = TRUE)

################################################################################
## 1) Read data
################################################################################
df_cell <- read.xlsx("../Input_Data/Cell.xlsx", sheet = 1) ## cell concentration
df_bio  <- read.xlsx("../Input_Data/Cell.xlsx", sheet = 2) ## Biovolume_mm3_L

################################################################################
## 2) Long format + merge
################################################################################
extract_values <- function(data) {
  data %>%
    pivot_longer(
      cols = starts_with(c(
        "1#","2#","3#","4#","5#","6#","7#","8#","9#","10#","11#","12#","13#","14#","15#","16#","17#","18#","19#","20#",
        "21#","22#","23#","24#","25#","26#","27#","28#","29#","30#","31#","32#","33#","34#","35#")),
      names_to = "Number",
      values_to = "Values",
      values_drop_na = TRUE
    ) %>%
    mutate(Number = as.character(Number)) %>%
    select(中文名, 拉丁文名, 门, Number, Values)
}

cell_long <- extract_values(df_cell) %>% dplyr::rename(Cell_conc_10_4_cell_L = Values)
bio_long  <- extract_values(df_bio)  %>% dplyr::rename(Biovolume_mm3_L = Values) ### mg/L ~ mm3_L

dat <- merge(cell_long, bio_long, by = c("中文名","拉丁文名","门","Number"), all = TRUE) %>%
  dplyr::rename(
    Chinese_species = 中文名,
    Latin_species   = 拉丁文名,
    Chinese_phylum  = 门
  )

################################################################################
## 3) Tank from "Number" (e.g., "5#xxx")
################################################################################
list.cc <- ldply(strsplit(as.character(dat$Number), "[#]"))
dat$Tank <- as.integer(list.cc$V1)

################################################################################
## 4) Treatment / Replication / Day + clean + export
phylum_map <- c(
  "蓝藻" = "Cyanophyta",  "绿藻" = "Chlorophyta",  "硅藻" = "Bacillariophyta",
  "隐藻" = "Cryptophyta",  "甲藻" = "Dinophyta",  "裸藻" = "Euglenophyta", "金藻" = "Chrysophyta")

# Mapping from Latin genus to Chinese genus name
genus_map <- c("Chroomonas" = "蓝隐藻", "Cryptomonas" = "隐藻",  "Actinastrum" = "集星藻",  "Chiorogonium" = "绿梭藻",
               "Franceia" = "被棘藻",  "Micractinium" = "微芒藻",  "Nephrocytium" = "肾形藻",  "Oedogonium" = "鞘藻",
               "Pandorina" = "实球藻",  "Planctonema" = "游丝藻",  "Planktosphaeria" = "浮球藻",  "Polyedriopsis" = "多突藻",
               "Pteromonas" = "翼膜藻",  "Quadrigula" = "并联藻",  "Sphaerellopsis" = "拟球藻",  "Sphaerocystis" = "球囊藻",  
               "Tetrastrum" = "四星藻",  "Westella" = "韦氏藻",  "Westellopsis" = "拟韦斯藻",  "Chlamydomonas" = "衣藻",  
               "Chodatella" = "顶棘藻",  "Closterium" = "新月藻",  "Crucigenia" = "十字藻",  "Eudorina" = "空球藻", 
               "Golenkinia" = "多芒藻",  "Kirchneriella" = "蹄形藻",  "Ankistrodesmus" = "纤维藻",  "Pediastrum" = "盘星藻",
               "Chlorella" = "小球藻",  "Schroederia" = "弓形藻",  "Selenastrum" = "月牙藻",  "Coelastrum" = "空星藻",
               "Staurastrum" = "角星鼓藻",  "Cosmarium" = "鼓藻",  "Tetraedron" = "四角藻",  "Dictyosphaerium" = "网球藻",
               "Oocystis" = "卵囊藻",  "Scenedesmus" = "栅藻",  "Euglena" = "裸藻",  "Aphanizomenon" = "束丝藻",
               "Aphanothece" = "隐杆藻",  "Cuspidothrix" = "矛丝藻",  "Cylindrospermopsis" = "拟柱孢藻",  "Raphidiopisis" = "尖头藻",
               "Dactylococcopsis" = "蓝纤维藻",  "Limnothrix" = "泽丝藻",  "Phormidium" = "席藻",  "Planktothrix" = "浮丝藻",
               "Rhabdogloea" = "棒胶藻",  "Aphanocapsa" = "隐球藻",  "Merismopedia" = "平裂藻",  "Chroococcus" = "色球藻",
               "Dolichospermum" = "长孢藻",  "Microcystis" = "微囊藻",  "Oscillatoria" = "颤藻",  "Pseudanabaena" = "假鱼腥藻",
               "Ceratium" = "角藻",  "Gymnodinium" = "裸甲藻",  "Peridiniopsis" = "拟多甲藻",  "Peridinium" = "多甲藻",
               "Amphiprora" = "茧形藻",  "Achnanthes" = "曲壳藻",  "Aulacoseira" = "沟链藻",  "Coconeis" = "卵形藻",
               "Fragilaria" = "脆杆藻",  "Nitzschia" = "菱形藻",  "Rhizosolenia" = "根管藻",  "Skeletonema" = "骨条藻",
               "Gomphonema" = "异极藻",  "Synedra" = "针杆藻",  "Melosira" = "直链藻",  "Cyclotella" = "小环藻",
               "Ulnaria" = "肘形藻",  "Navicula" = "舟形藻")

################################################################################
final_data <- dat %>%
  mutate(
    Treatment = case_when(
      Tank == 1 ~ "sampling site1-1",
      Tank == 2 ~ "sampling site1-2",
      Tank == 3 ~ "sampling site2",
      Tank == 4 ~ "Initial",
      Tank %in% 5:8   ~ "0N0P",
      Tank %in% 9:11  ~ "0N0.05P",
      Tank %in% 12:15 ~ "0N0.1P",
      Tank %in% 16:19 ~ "0N0.2P",
      Tank %in% 20:23 ~ "2N0P",
      Tank %in% 24:27 ~ "2N0.05P",
      Tank %in% 28:31 ~ "2N0.1P",
      Tank %in% 32:35 ~ "2N0.2P",
      TRUE ~ "Unknown"
    ),
    Replication = case_when(
      Tank == 1 ~ 1L,
      Tank == 2 ~ 2L,
      Tank == 3 ~ 1L,
      Tank == 4 ~ 1L,
      Tank %in% 5:8   ~ Tank - 4L,
      Tank %in% 9:11  ~ Tank - 8L,
      Tank %in% 12:15 ~ Tank - 11L,
      Tank %in% 16:19 ~ Tank - 15L,
      Tank %in% 20:23 ~ Tank - 19L,
      Tank %in% 24:27 ~ Tank - 23L,
      Tank %in% 28:31 ~ Tank - 27L,
      Tank %in% 32:35 ~ Tank - 31L,
      TRUE ~ NA_integer_
    ),
    Day = case_when(
      Tank %in% 1:4  ~ -1,
      Tank %in% 5:35 ~  6,
      TRUE ~ NA_real_
    ),
    Latin_phylum = unname(phylum_map[as.character(Chinese_phylum)]),
    Expt_Number  = "XMGS03",
    Cells_mL     = Cell_conc_10_4_cell_L * 10
  ) %>%
  select(Expt_Number, Tank, Treatment, Replication, Day,
         Latin_phylum, Chinese_phylum,
         Latin_species, Chinese_species,
         Cells_mL, Biovolume_mm3_L) %>%
  filter(!Treatment %in% c("sampling site2", "sampling site1-1", "sampling site1-2")) %>%
  mutate(
    Expt_Number    = factor(Expt_Number),
    Treatment      = factor(Treatment, levels = c("Initial","0N0P","0N0.05P","0N0.1P","0N0.2P","2N0P","2N0.05P","2N0.1P","2N0.2P")),
    Latin_phylum   = factor(Latin_phylum),
    Chinese_phylum = factor(Chinese_phylum),
    Latin_species  = factor(Latin_species),
    Chinese_species= factor(Chinese_species)
  )

################################################################################
###merge之后，cell/Biovolume_mm3_L两列数据不对等，就是说很多存在细胞数的并没有计算对应Biovolume_mm3_L
# 0) 确保是 numeric（避免读入成字符）
final_data <- final_data %>%
  mutate(
    Cells_mL  = suppressWarnings(as.numeric(Cells_mL)),
    Biovolume_mm3_L = suppressWarnings(as.numeric(Biovolume_mm3_L))
  )

# 1) 删掉：Cells 与 Biovolume_mm3_L 同时为 0 或 NA 的行
final_data <- final_data %>%
  filter(!( (is.na(Cells_mL)  | Cells_mL  == 0) & (is.na(Biovolume_mm3_L) | Biovolume_mm3_L == 0) ))

# 2) 全局兜底模型（当某个物种完全没有配对数据时用）
global_pair <- final_data %>%
  filter(!is.na(Cells_mL), !is.na(Biovolume_mm3_L), Cells_mL > 0, Biovolume_mm3_L > 0)

global_fit_Bio_on_Cell <- if(nrow(global_pair) >= 2) lm(Biovolume_mm3_L ~ Cells_mL, data = global_pair) else NULL
global_fit_Cell_on_Bio <- if(nrow(global_pair) >= 2) lm(Cells_mL  ~ Biovolume_mm3_L, data = global_pair) else NULL

# 3) 物种内补齐
final_data <- final_data %>%
  group_by(Latin_species) %>%
  group_modify(function(df, key){
    
    # 物种内的配对数据（两列都>0）
    pair <- df %>% filter(!is.na(Cells_mL), !is.na(Biovolume_mm3_L), Cells_mL > 0, Biovolume_mm3_L > 0)
    
    # ---- (A) 需要补 Biovolume_mm3_L：Cells_mL > 0 且 Biovolume_mm3_L 缺/为0
    need_bio <- which(df$Cells_mL > 0 & (is.na(df$Biovolume_mm3_L) | df$Biovolume_mm3_L == 0))
    if(length(need_bio) > 0){
      if(nrow(pair) >= 2){
        fit <- lm(Biovolume_mm3_L ~ Cells_mL, data = pair)
        df$Biovolume_mm3_L[need_bio] <- pmax(0, predict(fit, newdata = df[need_bio, , drop = FALSE]))
      } else if(nrow(pair) == 1){
        slope <- pair$Biovolume_mm3_L[1] / pair$Cells_mL[1]
        df$Biovolume_mm3_L[need_bio] <- pmax(0, slope * df$Cells_mL[need_bio])
      } else if(!is.null(global_fit_Bio_on_Cell)){
        df$Biovolume_mm3_L[need_bio] <- pmax(0, predict(global_fit_Bio_on_Cell, newdata = df[need_bio, , drop = FALSE]))
      }
    }
    
    # ---- (B) 需要补 Cells_mL：Biovolume_mm3_L > 0 且 Cells_mL 缺/为0
    need_cell <- which(df$Biovolume_mm3_L > 0 & (is.na(df$Cells_mL) | df$Cells_mL == 0))
    if(length(need_cell) > 0){
      if(nrow(pair) >= 2){
        fit <- lm(Cells_mL ~ Biovolume_mm3_L, data = pair)
        df$Cells_mL[need_cell] <- pmax(0, predict(fit, newdata = df[need_cell, , drop = FALSE]))
      } else if(nrow(pair) == 1){
        slope <- pair$Cells_mL[1] / pair$Biovolume_mm3_L[1]
        df$Cells_mL[need_cell] <- pmax(0, slope * df$Biovolume_mm3_L[need_cell])
      } else if(!is.null(global_fit_Cell_on_Bio)){
        df$Cells_mL[need_cell] <- pmax(0, predict(global_fit_Cell_on_Bio, newdata = df[need_cell, , drop = FALSE]))
      }
    }
    df
  }) %>%
  ungroup()

################################################################################
### separate N_add, P_add
final_data2 <- final_data %>% mutate(
  N_add = case_when(
    grepl("^0N", Treatment) ~ "0N",
    grepl("^2N", Treatment) ~ "2N",
    TRUE ~ NA_character_
  ),
  P_add = case_when(
    grepl("0P$", Treatment)      ~ "0P",
    grepl("0.05P$", Treatment)   ~ "0.05P",
    grepl("0.1P$", Treatment)    ~ "0.1P",
    grepl("0.2P$", Treatment)    ~ "0.2P",
    TRUE ~ NA_character_
  )
)

final_data2$N_add <- as.factor(final_data2$N_add)
final_data2$P_add <- as.factor(final_data2$P_add)

##check the initial condition
Initial = final_data2[final_data2$Treatment =='Initial',]

################################################################################
library(stringr)

final_data2 <- final_data2 %>%
  mutate(
    Latin_species = str_replace_all(Latin_species, "\u00A0", " "), ### see if there are blank spaces
    Latin_species = str_squish(Latin_species),
    
    # 2) 提取属名：取第一个“词”
    Genus_Latin = word(Latin_species, 1)
  )

################################################################################
### next step, to give shape to all the cyanophyta genus, based on the reference file: Algae_shape.xlsx
library(readxl)
shape_df <- read_excel("/Users/manxiao/My Drive/08_Reference/Algae_shape.xlsx")

shape_df <- shape_df %>%
  mutate(
    Genus_Latin = str_replace_all(Genus_Latin, "\u00A0", " "),
    Genus_Latin = str_squish(Genus_Latin)
  )

final_data3 <- final_data2 %>%
  mutate(Genus_key = tolower(Genus_Latin)) %>%
  left_join(
    shape_df %>% mutate(Genus_key = tolower(Genus_Latin)) %>% select(Genus_key, Morphology),
    by = "Genus_key"
  ) %>%
  select(-Genus_key)


write.xlsx(final_data3, "../Output_Data/Cell_tidy.xlsx")


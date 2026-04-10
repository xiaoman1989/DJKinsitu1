library(openxlsx)
library(plyr)
library(lubridate)

## -----------------------------
## 0) 读入数据
## -----------------------------
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

dir.create("../Output_Figures", showWarnings = FALSE, recursive = TRUE)

dat <- openxlsx::read.xlsx("../Input_Data/metero_djk1.xlsx", sheet = 1)
dat <- as.data.frame(dat, stringsAsFactors = FALSE)

## -----------------------------
## 1) 设定筛选时间：2024-08-25 ~ 2024-08-31（含31日整天）
## -----------------------------
start_time <- ymd_h("2024-08-25 00")
end_time   <- ymd_h("2024-09-01 00")   # 用“< 9/1 00:00”来包含 8/31 全部小时

## -----------------------------
## 2) 清洗数据 + 生成 datetime
## -----------------------------
dat$year  <- as.integer(dat$year)
dat$month <- as.integer(dat$month)
dat$day   <- as.integer(dat$day)
dat$hour  <- as.integer(dat$hour)

dat$station_no <- trimws(as.character(dat$station_no))
dat$station    <- trimws(as.character(dat$station))

dat$air_temp        <- as.numeric(dat$air_temp)
dat$wind_speed_m_s  <- as.numeric(dat$wind_speed_m_s)
dat$rainfall_mm     <- as.numeric(dat$rainfall_mm)
dat$short_radi_W_m2 <- as.numeric(dat$short_radi_W_m2)

dat$datetime <- ymd_h(sprintf("%04d-%02d-%02d %02d",
                              dat$year, dat$month, dat$day, dat$hour))

## 去掉无效时间
dat2 <- dat[!is.na(dat$datetime), , drop = FALSE]

## 筛选时间段
dat2 <- dat2[dat2$datetime >= start_time & dat2$datetime < end_time, , drop = FALSE]

## 排序
dat2 <- dat2[order(dat2$station_no, dat2$station, dat2$datetime), , drop = FALSE]

## -----------------------------
## 3) 统计汇总（mean / sd / max）
## -----------------------------
stat_tbl <- ddply(
  dat2,
  .(station_no, station, year, month),
  summarise,
  air_temp_mean    = mean(air_temp, na.rm = TRUE),
  air_temp_sd      = sd(air_temp, na.rm = TRUE),
  air_temp_max     = max(air_temp, na.rm = TRUE),
  
  wind_speed_mean  = mean(wind_speed_m_s, na.rm = TRUE),
  wind_speed_sd    = sd(wind_speed_m_s, na.rm = TRUE),
  wind_speed_max   = max(wind_speed_m_s, na.rm = TRUE),
  
  rainfall_mean    = mean(rainfall_mm, na.rm = TRUE),
  rainfall_sd      = sd(rainfall_mm, na.rm = TRUE),
  rainfall_max     = max(rainfall_mm, na.rm = TRUE),
  
  short_radi_mean  = mean(short_radi_W_m2, na.rm = TRUE),
  short_radi_sd    = sd(short_radi_W_m2, na.rm = TRUE),
  short_radi_max   = max(short_radi_W_m2, na.rm = TRUE)
)
print(stat_tbl)

## -----------------------------
## 4) 用气温估算水温：深水水库一阶滞后模型
## -----------------------------
tau_days  <- 24
tau_hours <- tau_days * 24
k <- 1 - exp(-1 / tau_hours)

calc_water_temp <- function(Ta){
  Ta <- as.numeric(Ta)
  n <- length(Ta)
  
  if(n == 0) return(numeric(0))
  
  Tw <- rep(NA_real_, n)
  
  non_na_idx <- which(!is.na(Ta))
  if(length(non_na_idx) == 0) return(Tw)
  
  Tw0 <- mean(head(Ta, 24), na.rm = TRUE)
  if(is.na(Tw0)) Tw0 <- Ta[non_na_idx[1]]
  
  Tw[1] <- Tw0
  
  if(n >= 2){
    for(i in 2:n){
      if(is.na(Ta[i])){
        Tw[i] <- Tw[i - 1]
      } else {
        Tw[i] <- Tw[i - 1] + k * (Ta[i] - Tw[i - 1])
      }
    }
  }
  
  Tw <- pmin(pmax(Tw, 0), 35)
  return(Tw)
}

## 按站点分别计算水温
dat_water <- ddply(
  dat2,
  .(station_no, station),
  function(x){
    x <- x[order(x$datetime), , drop = FALSE]
    x$water_temp_est <- calc_water_temp(x$air_temp)
    x
  }
)

dat_water <- as.data.frame(dat_water, stringsAsFactors = FALSE)

cat("\n===== summary of water_temp_est =====\n")
print(summary(dat_water$water_temp_est))

## -----------------------------
## 5) 估算 PAR
## -----------------------------
dat_water$par_est <- dat_water$short_radi_W_m2 * 2.0

## -----------------------------
## 6) 选丹江口站点

djk_dat_water <- dat_water[grepl("丹江口", dat_water$station), , drop = FALSE]


## 再按时间排序
djk_dat_water <- djk_dat_water[order(djk_dat_water$datetime), , drop = FALSE]

## -----------------------------
## 7) 检查统计量
## -----------------------------
cat("\n===== water temperature stats =====\n")
print(range(djk_dat_water$water_temp_est, na.rm = TRUE))
print(mean(djk_dat_water$water_temp_est, na.rm = TRUE))
print(sd(djk_dat_water$water_temp_est, na.rm = TRUE))

cat("\n===== PAR stats =====\n")
print(range(djk_dat_water$par_est, na.rm = TRUE))

par_day <- djk_dat_water[
  djk_dat_water$short_radi_W_m2 > 0 & !is.na(djk_dat_water$par_est),
  ,
  drop = FALSE
]

if(nrow(par_day) == 0){
  stop("白天 PAR 数据为空，无法作图。")
}

par_range <- range(par_day$par_est, na.rm = TRUE)
par_mean  <- mean(par_day$par_est, na.rm = TRUE)
par_sd    <- sd(par_day$par_est, na.rm = TRUE)

print(par_range)
print(par_mean)
print(par_sd)

## -----------------------------
## 8) 作图参数准备
## -----------------------------
ylim_temp <- range(djk_dat_water$water_temp_est, na.rm = TRUE)

if(!all(is.finite(ylim_temp))){
  stop("water_temp_est 没有有效数值，请检查水温估算结果。")
}

ylim_temp <- c(floor(ylim_temp[1]), ceiling(ylim_temp[2]))

if(diff(ylim_temp) == 0){
  ylim_temp <- ylim_temp + c(-1, 1)
}

par_min <- min(par_day$par_est, na.rm = TRUE)
par_max <- max(par_day$par_est, na.rm = TRUE)

if(!is.finite(par_min) || !is.finite(par_max)){
  stop("PAR 没有有效数值，无法作图。")
}

if(par_max == par_min){
  par_scaled <- rep(mean(ylim_temp), nrow(djk_dat_water))
  ticks_par  <- par_min
  ticks_y    <- mean(ylim_temp)
} else {
  par_scaled <- (djk_dat_water$par_est - par_min) / (par_max - par_min) *
    diff(ylim_temp) + ylim_temp[1]
  
  ticks_par <- pretty(c(par_min, par_max), n = 5)
  ticks_y   <- (ticks_par - par_min) / (par_max - par_min) *
    diff(ylim_temp) + ylim_temp[1]
}

## -----------------------------
## 9) 作图
## -----------------------------
jpeg("../Output_Figures/Temp_PAR_dual_axis.jpg",
     width = 2800, height = 1200, res = 300)

par(
  mar = c(5, 5, 1, 5),
  family = "sans",
  cex.lab = 1.2,
  cex.axis = 1.0
)

plot(
  djk_dat_water$datetime,
  djk_dat_water$water_temp_est,
  type = "l",
  lwd  = 2,
  col  = "red",
  xlim = c(start_time, end_time - hours(1)),
  ylim = ylim_temp,
  xaxt = "n",
  xlab = "Date",
  ylab = expression("Water temperature (" * degree * "C)")
)

axis.POSIXct(
  1,
  at = seq(start_time, end_time - hours(1), by = "1 day"),
  format = "%m-%d"
)

axis(2, col.axis = "red")

lines(
  djk_dat_water$datetime,
  par_scaled,
  col = "blue",
  lwd = 2
)

axis(4, at = ticks_y, labels = ticks_par, col.axis = "blue")
mtext(
  expression("Ambient PAR (" * mu * "mol photons m"^-2 * " s"^-1 * ")"),
  side = 4,
  line = 3.5,
  col = "blue"
)

legend(
  "topleft",
  legend = c("Estimated water temperature", "Estimated PAR"),
  col = c("red", "blue"),
  lwd = 2,
  bty = "n",
  cex = 1
)

dev.off()
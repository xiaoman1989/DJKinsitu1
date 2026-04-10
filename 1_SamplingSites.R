### Plot vertical profiles (2 rows × 3 cols): Temp, Chl-a, DO, Cond, ph, Light
library(readxl)
library(dplyr)

# -----------------------------
# 1) Read data
# -----------------------------
dirName <- "~/My Drive/00_Project/XMGS03_DJKinsitu/Final_Codes"
setwd(dirName)

## Site 1
site1_temp <- read_excel("../Input_Data/ysi_site1_temp.xlsx")   |> na.omit()
site1_chla <- read_excel("../Input_Data/ysi_site1_chla.xlsx")   |> na.omit()
site1_do   <- read_excel("../Input_Data/ysi_site1_od.xlsx")     |> na.omit()
site1_cond <- read_excel("../Input_Data/ysi_site1_cond.xlsx")   |> na.omit()
site1_pH   <- read_excel("../Input_Data/ysi_site1_pH.xlsx")     |> na.omit()
site1_par  <- read_excel("../Input_Data/Licor_site1_PAR.xlsx")  |> na.omit()

## Site 2
safe_read <- function(path){
  if (file.exists(path)) return(na.omit(read_excel(path)))
  return(NULL)
}

site2_temp <- safe_read("../Input_Data/ysi_site2_temp.xlsx")
site2_chla <- safe_read("../Input_Data/ysi_site2_chla.xlsx")
site2_do   <- safe_read("../Input_Data/ysi_site2_od.xlsx")
site2_cond <- safe_read("../Input_Data/ysi_site2_cond.xlsx")
site2_pH  <- safe_read("../Input_Data/ysi_site2_pH.xlsx")
site2_par  <- safe_read("../Input_Data/Licor_site2_PAR.xlsx")

# Add site labels
add_site <- function(df, name){
  if(!is.null(df)) df$Site <- name
  df
}

site1_temp <- add_site(site1_temp,"Site 1")
site1_chla <- add_site(site1_chla,"Site 1")
site1_do   <- add_site(site1_do,"Site 1")
site1_cond <- add_site(site1_cond,"Site 1")
site1_pH  <- add_site(site1_pH,"Site 1")
site1_par  <- add_site(site1_par,"Site 1")

site2_temp <- add_site(site2_temp,"Site 2")
site2_chla <- add_site(site2_chla,"Site 2")
site2_do   <- add_site(site2_do,"Site 2")
site2_cond <- add_site(site2_cond,"Site 2")
site2_pH  <- add_site(site2_pH,"Site 2")
site2_par  <- add_site(site2_par,"Site 2")

# -----------------------------
# 2) Helper functions
# -----------------------------
prep_profile <- function(df1, df2, xcol, ycol="Vertical_Position_m"){
  
  df <- df1[,c(xcol,ycol,"Site")]
  
  if(!is.null(df2)){
    df <- rbind(df, df2[,c(xcol,ycol,"Site")])
  }
  
  df <- df[is.finite(df[[xcol]]) & is.finite(df[[ycol]]),]
  df <- df[order(df$Site, df[[ycol]]),]
  
  df
}

avg_by_depth <- function(df, xcol, ycol="Vertical_Position_m"){
  
  aggregate(df[[xcol]],
            by=list(Site=df$Site,
                    Depth=df[[ycol]]),
            FUN=mean, na.rm=TRUE) |>
    `colnames<-`(c("Site",ycol,xcol))
}

plot_two_sites <- function(df, xcol, xlab, ylab="Water depth (m)",
                           col1="red", col2="blue",
                           dot_cex=1.8, text_cex=2,
                           show_legend=FALSE){
  
  ylim_use <- rev(range(df$Vertical_Position_m))
  xlim_use <- range(df[[xcol]])
  
  d1 <- df[df$Site=="Site 1",]
  
  plot(d1[[xcol]], d1$Vertical_Position_m,
       pch=16, col=col1, cex=dot_cex,
       xlim=xlim_use, ylim=ylim_use,
       xlab=xlab, ylab=ylab)
  
  d2 <- df[df$Site=="Site 2",]
  
  if(nrow(d2)>0){
    points(d2[[xcol]], d2$Vertical_Position_m,
           pch=16, col=col2, cex=dot_cex)
  }
  
  if(show_legend){
    legend("bottomright",
           legend=c("Site 1","Site 2")[c(TRUE,nrow(d2)>0)],
           col=c(col1,col2)[c(TRUE,nrow(d2)>0)],
           pch=16, bty="n",
           cex=text_cex)
  }
}

# ---- Panel label: (A) (B) ... ----
add_panel_label <- function(label){
  
  mtext(label,
        side = 3,      # top
        adj  = 0.3,      # left
        line = -3,   # move inside
        cex  = 1.8,
        font = 1)      # bold
}

# -----------------------------
# 3) Light model
# -----------------------------
fit_light_nls <- function(dat){
  
  dat <- dat |> filter(is.finite(Depth),
                       is.finite(I),
                       I>0)
  
  if(nrow(dat)<3) return(NULL)
  
  I0_start <- dat$I[which.min(dat$Depth)]
  k_start  <- 0.5/max(dat$Depth)
  
  nls(I ~ I0*exp(-k*Depth),
      data=dat,
      start=list(I0=I0_start,k=k_start),
      control=nls.control(maxiter=300,warnOnly=TRUE))
}

plot_light_fit <- function(par_df,
                           xlab="Light intensity (PAR)",
                           ylab="Water depth (m)",
                           col1="red", col2="blue",
                           dot_cex=1.8, text_cex=2){
  
  df <- par_df |>
    mutate(Depth=abs(Vertical_Position_m),
           I=light_intensity) |>
    filter(is.finite(Depth),is.finite(I))
  
  ylim_use <- rev(range(df$Depth))
  xlim_use <- range(df$I)
  
  d1 <- df |> filter(Site=="Site 1",I>0)
  d2 <- df |> filter(Site=="Site 2",I>0)
  
  fit1 <- if(nrow(d1)>=3) fit_light_nls(d1) else NULL
  fit2 <- if(nrow(d2)>=3) fit_light_nls(d2) else NULL
  
  plot(d1$I,d1$Depth,
       pch=16,col=col1,cex=dot_cex,
       xlim=xlim_use,ylim=ylim_use,
       xlab=xlab,ylab=ylab)
  
  if(nrow(d2)>0){
    points(d2$I,d2$Depth,
           pch=16,col=col2,cex=dot_cex)
  }
  
  if(!is.null(fit1)){
    z <- seq(min(d1$Depth),max(d1$Depth),len=200)
    pred <- predict(fit1,data.frame(Depth=z))
    lines(pred,z,col=col1,lwd=2)
    
    k1 <- coef(fit1)["k"]
    zeu1 <- 4.605/k1
  }
  
  if(!is.null(fit2)){
    z <- seq(min(d2$Depth),max(d2$Depth),len=200)
    pred <- predict(fit2,data.frame(Depth=z))
    lines(pred,z,col=col2,lwd=2)
    
    k2 <- coef(fit2)["k"]
    zeu2 <- 4.605/k2
  }
  
  xx <- xlim_use[2]
  yy <- ylim_use[1]
  
  text(xx,yy,
       expression(I(z)==I[0]*e^{-k*z}),
       pos=2,cex=text_cex)
  
  if(!is.null(fit1)){
    text(xx,yy+diff(ylim_use)*0.12,
         bquote(k==.(round(k1,2))*","~Z[eu]==.(round(zeu1,2))~"m"),
         pos=2,col=col1,cex=text_cex)
  }
  
  if(!is.null(fit2)){
    text(xx,yy+diff(ylim_use)*0.24,
         bquote(k==.(round(k2,2))*","~Z[eu]==.(round(zeu2,2))~"m"),
         pos=2,col=col2,cex=text_cex)
  }
}

# -----------------------------
# 4) Build datasets
# -----------------------------
temp_df <- prep_profile(site1_temp,site2_temp,"Temp_℃")
chla_df <- prep_profile(site1_chla,site2_chla,"Chlorophyll_ug_L")
do_df   <- prep_profile(site1_do,site2_do,"ODO_mg_L")
cond_df <- prep_profile(site1_cond,site2_cond,"Cond_μS_cm")
pH_df  <- prep_profile(site1_pH,site2_pH,"pH")

site1_par2 <- avg_by_depth(site1_par,"light_intensity")
site2_par2 <- if(is.null(site2_par)) NULL else avg_by_depth(site2_par,"light_intensity")

par_df <- prep_profile(site1_par2,site2_par2,"light_intensity")

# -----------------------------
# 5) Plot
# -----------------------------
my.cex <- 2.3
pdf("../Output_Figures/SamplingSites_6panels.jpg", width=12,height=10,family="sans")

par(family="sans",
    mfrow=c(2,3),
    mar=c(5.5,5.5,2,1),
    mgp=c(3.5,1.2,0),
    cex.lab=2.2,
    cex.axis=2.2)

# (A) Temperature
plot_two_sites(temp_df,"Temp_℃",
               expression(paste("Temperature (",degree,"C)")),
               show_legend=TRUE,
               text_cex=my.cex)
add_panel_label("(a)")

# (B) Chlorophyll-a
plot_two_sites(chla_df,"Chlorophyll_ug_L",
#               expression(paste("Chlorophyll ",italic(a)," (",mu,"g L"^-1,")")),
               expression(paste("Chlorophyll fluorescence (",mu,"g L"^-1,")")),
               text_cex=my.cex)
add_panel_label("(b)")

# (C) DO
plot_two_sites(do_df,"ODO_mg_L",
               expression(paste("DO (mg L"^-1,")")),
               text_cex=my.cex)
add_panel_label("(c)")

# (D) Conductivity
plot_two_sites(cond_df,"Cond_μS_cm",
               expression(paste("Conductivity (",mu,"S cm"^-1,")")),
               text_cex=my.cex)
add_panel_label("(d)")

# (E) pH
plot_two_sites(pH_df,"pH",
               expression(paste("pH")),
               text_cex=my.cex)
add_panel_label("(e)")

# (F) Light / PAR
plot_light_fit(par_df,
               text_cex=my.cex)
add_panel_label("(f)")

dev.off()
rm(list=ls())

library(lme4)
library(gridExtra)
library(grid)

comppath <- ""
source(paste0(comppath,"CrossValidations_Functions.R"))

L2YO_P_N <- readRDS("L2YO_P_N_SW.RDS") 
L2YO_P_N_ran <- read.csv("L2YO_P_N_ran.csv") 

L2YO_P_D <- readRDS("L2YO_P_D_SW.RDS") 
L2YO_P_D_ran <- read.csv("L2YO_P_D_ran.csv") 

L2YO_W_N <- readRDS("L2YO_W_N_SW.RDS") 
L2YO_W_N_ran <- read.csv("L2YO_W_N_ran.csv")

L2YO_W_D <- readRDS("L2YO_W_D_SW.RDS") 
L2YO_W_D_ran <- read.csv("L2YO_W_D_ran.csv") 


#### SW plot ####

(figPN <- CV_SW_plot(sw_null=L2YO_P_N[[2]],sw=L2YO_P_N[[1]]))
(figPD <- CV_SW_plot(sw_null=L2YO_P_D[[2]],sw=L2YO_P_D[[1]]))
(figWN <- CV_SW_plot(sw_null=L2YO_W_N[[2]],sw=L2YO_W_N[[1]]))
(figWD <- CV_SW_plot(sw_null=L2YO_W_D[[2]],sw=L2YO_W_D[[1]]))

space <- ggplot() + theme_void()

row1 <- grid.arrange(space,figPN,space,figPD,ncol=4,widths=c(0.2,1,0.2,1))
row2 <- grid.arrange(space,figWN,space,figWD,ncol=4,widths=c(0.2,1,0.2,1))


Fig <- grid.arrange(row1,space,row2,nrow=3,heights=c(1,0.02,1)) #10*13
grid.lines(x=c(0.51,0.575), y=c(0.75,0.75), gp=gpar(fill="black", lwd=3), 
           arrow=arrow(type="closed", length=unit(2,"mm")))
grid.lines(x=c(0.51,0.575), y=c(0.25,0.25), gp=gpar(fill="black", lwd=3), 
           arrow=arrow(type="closed", length=unit(2,"mm")))
grid.lines(x=c(0.02,0.98), y=c(0.5,0.5), gp=gpar(fill="black", lwd=0.5))
grid.text(label="Detrend",x=(0.54), y=(0.23), rot=0,gp=gpar(fontsize=15))
grid.text(label="Detrend",x=(0.54), y=(0.73), rot=0,gp=gpar(fontsize=15))
grid.text(label="Parturition date",x=(0.035), y=(0.75), rot=90,gp=gpar(fontsize=27))
grid.text(label="Birth weight",x=(0.035), y=(0.25), rot=90,gp=gpar(fontsize=27))

grid.text(label="a",x=(0.11), y=(0.965), rot=0,gp=gpar(fontsize=20))
grid.text(label="b",x=(0.61), y=(0.965), rot=0,gp=gpar(fontsize=20))
grid.text(label="c",x=(0.11), y=(0.46), rot=0,gp=gpar(fontsize=20))
grid.text(label="d",x=(0.61), y=(0.46), rot=0,gp=gpar(fontsize=20))


#### Permutation plot ####



PS <- CV_ran_plot(df=L2YO_P_N[[1]], dfran=L2YO_P_N_ran,sw_null=L2YO_P_N[[2]])
PD <- CV_ran_plot(df=L2YO_P_D[[1]], dfran=L2YO_P_D_ran,sw_null=L2YO_P_D[[2]])
WS <- CV_ran_plot(df=L2YO_W_N[[1]], dfran=L2YO_W_N_ran,sw_null=L2YO_W_N[[2]])
WD <- CV_ran_plot(df=L2YO_W_D[[1]], dfran=L2YO_W_D_ran,sw_null=L2YO_W_D[[2]])



space <- ggplot() + theme_void()
row1 <- grid.arrange(space,PS,space,PD,ncol=4,widths=c(0.2,1,0.2,1))
row2 <- grid.arrange(space,WS,space,WD,ncol=4,widths=c(0.2,1,0.2,1))


Fig <- grid.arrange(row1,space,row2,nrow=3,heights=c(1,0.02,1)) #10*13
grid.lines(x=c(0.51,0.575), y=c(0.75,0.75), gp=gpar(fill="black", lwd=3), 
           arrow=arrow(type="closed", length=unit(2,"mm")))
grid.lines(x=c(0.51,0.575), y=c(0.25,0.25), gp=gpar(fill="black", lwd=3), 
           arrow=arrow(type="closed", length=unit(2,"mm")))
grid.lines(x=c(0.02,0.98), y=c(0.5,0.5), gp=gpar(fill="black", lwd=0.5))
grid.text(label="Detrend",x=(0.54), y=(0.23), rot=0,gp=gpar(fontsize=15))
grid.text(label="Detrend",x=(0.54), y=(0.73), rot=0,gp=gpar(fontsize=15))
grid.text(label="Parturition date",x=(0.035), y=(0.75), rot=90,gp=gpar(fontsize=27))
grid.text(label="Birth weight",x=(0.035), y=(0.25), rot=90,gp=gpar(fontsize=27))
grid.text(label="a",x=(0.11), y=(0.965), rot=0,gp=gpar(fontsize=20))
grid.text(label="b",x=(0.61), y=(0.965), rot=0,gp=gpar(fontsize=20))
grid.text(label="c",x=(0.11), y=(0.46), rot=0,gp=gpar(fontsize=20))
grid.text(label="d",x=(0.61), y=(0.46), rot=0,gp=gpar(fontsize=20))


#### Quantitative results ####

dates <- clim_data[,c("EstimateDate","OrdinalDate")] 
dates <- dates[c(169:898),]
dates$col <- 730:1
dates$Date <- as.Date(dates$EstimateDate, "%m/%d/%Y")
dates$MonthDay <- format(dates$Date,"%d/%m")


CV_SW_results <- function(df_all,dfran,sw_null){
  dfran$deltaMSE <- dfran$minMSE-dfran$nullMSE
  df_all$deltaMSE <- df_all$mse_mn-sw_null
  prob <- ecdf(dfran$deltaMSE)
  
  min_deltaMSE <- round(min(df_all$deltaMSE),2)
  ran_LCI <- round(quantile(prob, probs=c(0.025)),2)
  ran_UCI <- round(quantile(prob, probs=c(0.975)),2)
  ran_pval <- round(prob(min(df_all$deltaMSE)),2)
  
  row <- which(df_all$deltaMSE==min(df_all$deltaMSE)) 

  wndw_T <- paste(dates$MonthDay[which(dates$col==df_all$end[row])],"-",dates$MonthDay[which(dates$col==df_all$start[row])])

  return(list(c("min_deltaMSE"=min_deltaMSE,
                "ran_LCI"=ran_LCI,
                "ran_UCI"=ran_UCI,
                "ran_pval"=ran_pval,
                "wndw_T"=wndw_T)))
}

qu_res_PD <- CV_SW_results(df_all=L2YO_P_D[[1]],dfran=L2YO_P_D_ran,sw_null=L2YO_P_D[[2]])[[1]]
qu_res_PN <- CV_SW_results(df_all=L2YO_P_N[[1]],dfran=L2YO_P_N_ran,sw_null=L2YO_P_N[[2]])[[1]]

qu_res_WD <- CV_SW_results(df_all=L2YO_W_D[[1]],dfran=L2YO_W_D_ran,sw_null=L2YO_W_D[[2]])[[1]]
qu_res_WN <- CV_SW_results(df_all=L2YO_W_N[[1]],dfran=L2YO_W_N_ran,sw_null=L2YO_W_N[[2]])[[1]]


qu_res_PD
qu_res_PN

qu_res_WD
qu_res_WN

L2YO_P_N[[2]]
L2YO_P_D[[2]]


## MSE for window identified by AIC sliding window

mods <- read.csv("SlidingWindows.csv")

i=2

df_all <- read.csv(paste0(mods$Name[i],".csv"))
which(L2YO_P_N[[1]]$wndw_ID=="day_-42_for_420")
L2YO_P_N[[1]][which(L2YO_P_N[[1]]$wndw_ID=="day_-42_for_420"),"mse_mn"]-min(L2YO_P_N[[1]]$mse_mn)


i=18
df_all <- read.csv(paste0(mods$Name[i],".csv"))
which(L2YO_W_N[[1]]$wndw_ID=="day_112_for_70")
L2YO_W_N[[1]][which(L2YO_W_N[[1]]$wndw_ID=="day_112_for_70"),"mse_mn"]-min(L2YO_W_N[[1]]$mse_mn)


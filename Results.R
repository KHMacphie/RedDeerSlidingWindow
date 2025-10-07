rm(list=ls())

library(grid)
library(grDevices)
library(forcats)
library(viridis)
library(ggnewscale)

comppath <- ""
source(paste0(comppath,"Functions.R"))
source(paste0(comppath,"DataFiles.R"))
setwd("")

mods <- read.csv("SlidingWindows.csv")

dates <- clim_data[,c("EstimateDate","OrdinalDate")] 
dates <- dates[c(169:898),]
dates$col <- 730:1
dates$Date <- as.Date(dates$EstimateDate, "%m/%d/%Y")
dates$MonthDay <- format(dates$Date,"%d/%m")

for(i in 1:nrow(mods)){ 
  
  #### Sliding Window Plot ####
  df_all <- read.csv(paste0("Results/",mods$Name[i],".csv"))
  dfran <- read.csv(paste0("Results/",mods$Name[i],"_ran.csv"))
  
  if(mods$ClimateVar[i]=="T"|mods$ClimateVar[i]=="R"|mods$ClimateVar[i]=="W"){  
    df <- df_all[,c("wndw_ID","start","end","deltaAIC","start_ord_ref")]
    df_long <- gather(df, key="side",value="column",2:3)
    df_long$neg_col <- -df_long$column
    
    grDevices::cairo_pdf(width=7,height=7,file=paste0("Results/Plots/",mods$Name[i],"_SW.pdf"))
    
    (plot <- ggplot(df_long, aes(neg_col,deltaAIC,group_by=wndw_ID))+
        geom_line()+
        geom_hline(yintercept=min(df$deltaAIC)+2,lty="dashed",col=2,lwd=1.2)+
        xlab("Date")+
        ylab(expression("\u0394AIC"))+
        theme_bw()+
        theme(plot.margin = unit(c(1,1,3,1), "lines"),
              text = element_text(size=15),
              axis.title = element_text(size=20)))
    
    if(mods$Duration[i]==1){
      Text1 = textGrob("y-1")
      Text2 = textGrob("y")
      Text3 = textGrob("Event", rot=90)
      
      yrange <- max(df$deltaAIC)-min(df$deltaAIC)
      ymin_l <- 0.1988859 
      ymax_l <- 0.1670642 
      ymax_a <- 0.0509148 
      ytext_l <- 0.2227523 
      ytext_a <- 0.0636435 
      
      
      p <- (plot+
              scale_x_continuous(breaks = c(-351,-320,-289,-259,-228,-198,-167,-136,-108,-77,-47,-16),
                                 labels = c("J","A","S","O","N","D","J","F","M","A","M","J"))+
              annotation_custom(grob = linesGrob(), xmin = -364, xmax = -364, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -364, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -169, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = Text1,  xmin = -364, xmax = -169, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
              
              annotation_custom(grob = linesGrob(), xmin = -167, xmax = -167, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
              annotate("segment", x=0, y=min(df$deltaAIC)-(ymin_l*yrange), xend=0, yend=min(df$deltaAIC)-(ymax_a*yrange), arrow=arrow(length=unit(0.3, "cm"))) +
              annotation_custom(grob = Text2,  xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
              annotation_custom(grob = Text3,  xmin = 9, xmax = 9, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_a*yrange))+
              coord_cartesian(ylim = c(min(df$deltaAIC), max(df$deltaAIC)), clip="off"))
      
      gt <- ggplot_gtable(ggplot_build(p))
      grid.draw(gt) #7*7"
    }
    
    
    if(mods$Duration[i]==2){
      
      Text1 = textGrob("y-1")
      Text2 = textGrob("y")
      Text3 = textGrob("Event", rot=90)
      Text4 = textGrob("y-2")
      
      yrange <- max(df$deltaAIC)-min(df$deltaAIC)
      ymin_l <- 0.1988859 
      ymax_l <- 0.1670642 
      ymax_a <- 0.0509148 
      ytext_l <- 0.2227523 
      ytext_a <- 0.0636435 
      
      
      p <- (plot+
              scale_x_continuous(breaks = c(-717,-686,-655,-625,-594,-564,-533,-503,-474,-443,-413,-382,-352,-321,-290,-260,-229,-199,-168,-137,-109,-78,-48,-17),
                                 labels = c("J","A","S","O","N","D","J","F","M","A","M","J","J","A","S","O","N","D","J","F","M","A","M","J"))+
              
              annotation_custom(grob = linesGrob(), xmin = -730, xmax = -730, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -730, xmax = -534, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -534, xmax = -534, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = Text4,  xmin = -730, xmax = -534, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
              
              annotation_custom(grob = linesGrob(), xmin = -532, xmax = -532, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -532, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -169, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = Text1,  xmin = -532, xmax = -169, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
              
              annotation_custom(grob = linesGrob(), xmin = -167, xmax = -167, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
              annotation_custom(grob = linesGrob(), xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
              annotate("segment", x=0, y=min(df$deltaAIC)-(ymin_l*yrange), xend=0, yend=min(df$deltaAIC)-(ymax_a*yrange), arrow=arrow(length=unit(0.3, "cm"))) +
              annotation_custom(grob = Text2,  xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
              annotation_custom(grob = Text3,  xmin = 16, xmax = 16, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_a*yrange))+
              coord_cartesian(ylim = c(min(df$deltaAIC), max(df$deltaAIC)), clip="off"))
      
      gt <- ggplot_gtable(ggplot_build(p))
      grid.draw(gt) #7*7"
    }
    
    print(gt)
    dev.off()
  }
  
 
  #### Permutation Histogram ####
  grDevices::cairo_pdf(width=7,height=7,file=paste0("Results/Plots/",mods$Name[i],"_SWran.pdf"))
  
  (ran_plot <- ggplot(dfran, aes(x=deltaAIC)) +
      geom_histogram(color="black", fill="white")+
      geom_vline(xintercept=min(df$deltaAIC),lty="longdash",col=2,lwd=1.5)+
      theme_bw()+
      xlab(expression("Permutation \u0394AIC"))+
      ylab("Frequency")+
      scale_y_continuous(expand = c(0,0))+
      theme(axis.line = element_line(size = 0.5),
            panel.border = element_blank(),
            panel.grid = element_blank(),
            plot.margin = unit(c(2,1,3,1), "lines"),
            text = element_text(size=15),
            axis.title = element_text(size=20)))
  
  print(ran_plot)
  dev.off()
  
  prob <- ecdf(dfran$deltaAIC)
  
  mods$minAIC[i] <- round(min(df_all$deltaAIC),2)
  mods$ran_LCI[i] <- round(quantile(prob, probs=c(0.025)),2)
  mods$ran_UCI[i] <- round(quantile(prob, probs=c(0.975)),2)
  mods$ran_pval[i] <- round(prob(min(df_all$deltaAIC)),2)
  
  row <- which(df_all$deltaAIC==min(df_all$deltaAIC)) 
  
  if(mods$ClimateVar[i]=="T"){
    mods$wndw_T[i] <- paste(dates$MonthDay[which(dates$col==df_all$end[row])],"-",dates$MonthDay[which(dates$col==df_all$start[row])])
    mods$wndw_R[i] <- NA
    mods$wndw_W[i] <- NA
    
    mods$T_mn[i] <- round(df_all[row,"clim_var"],2)
    mods$T_sd[i] <- round(df_all[row,"clim_var_sd"],2)
    mods$R_mn[i] <- NA
    mods$R_sd[i] <- NA
    mods$W_mn[i] <- NA
    mods$W_sd[i] <- NA
  }
  
  if(mods$ClimateVar[i]=="R"){
    mods$wndw_R[i] <- paste(dates$MonthDay[which(dates$col==df_all$end[row])],"-",dates$MonthDay[which(dates$col==df_all$start[row])])
    mods$wndw_T[i] <- NA
    mods$wndw_W[i] <- NA
    
    mods$T_mn[i] <- NA
    mods$T_sd[i] <- NA
    mods$R_mn[i] <- round(df_all[row,"clim_var"],4)
    mods$R_sd[i] <- round(df_all[row,"clim_var_sd"],4)
    mods$W_mn[i] <- NA
    mods$W_sd[i] <- NA
  }
  
  if(mods$ClimateVar[i]=="W"){
    mods$wndw_W[i] <- paste(dates$MonthDay[which(dates$col==df_all$end[row])],"-",dates$MonthDay[which(dates$col==df_all$start[row])])
    mods$wndw_T[i] <- NA
    mods$wndw_R[i] <- NA
    
    mods$T_mn[i] <- NA
    mods$T_sd[i] <- NA
    mods$R_mn[i] <- NA
    mods$R_sd[i] <- NA
    mods$W_mn[i] <- round(df_all[row,"clim_var"],2)
    mods$W_sd[i] <- round(df_all[row,"clim_var_sd"],2)
  }
  
}

write.csv(mods,"Results/SlidWinResults.csv",row.names=F)
mods <- read.csv("Results/SlidWinResults.csv")
results <- mods[c(1,3,2,4,13,15,14,16,5,7,6,8,17,19,18,20,9,11,10,12,21,23,22,24),c(1,2,5,3,4)]
store <- pmatch(results$Name,mods$Name)
options(scipen = 999)

for(i in 1:nrow(results)){
  results$'Identified window'[i] <- if(results$ClimateVar[i]=="T"){mods$wndw_T[store[i]]} else 
    if(results$ClimateVar[i]=="R"){mods$wndw_R[store[i]]} else 
      if(results$ClimateVar[i]=="W"){mods$wndw_W[store[i]]}
  
  results$'Slope (SE)'[i] <- if(results$ClimateVar[i]=="T"){paste0(mods$T_mn[store[i]]," (",mods$T_sd[store[i]],")")} else 
    if(results$ClimateVar[i]=="R"){paste0(mods$R_mn[store[i]]," (",mods$R_sd[store[i]],")")} else 
      if(results$ClimateVar[i]=="W"){paste0(mods$W_mn[store[i]]," (",mods$W_sd[store[i]],")")}
}


results[,8] <- mods$minAIC[store]
colnames(results)[8] <- expression("\u0394AIC")

results$'95% Interval' <- paste(mods$ran_LCI[store],"-",mods$ran_UCI[store])	

results[,10] <- mods$ran_pval[store]
colnames(results)[10] <- expression("P(\u0394AIC)")

results$Detrend <- ifelse(results$Detrend=="D","Detrended","Not detrended")
colnames(results)[c(4,5)] <- c("Duration (years)","Detrended?")

results <- results[,-3]

write.csv(results,"Results/SlidWinResultsTable.csv",row.names=F)



SW_plot_1y <- function(name){
  #### Sliding Window Plot for 1 year timeframe ####
  df_all <- read.csv(paste0("Results/",name,".csv"))
  dfran <- read.csv(paste0("Results/",name,"_ran.csv"))
  
  df <- df_all[,c("wndw_ID","start","end","deltaAIC","start_ord_ref")]
  df_long <- gather(df, key="side",value="column",2:3)
  df_long$neg_col <- -df_long$column
  
  
  (plot <- ggplot(df_long, aes(neg_col,deltaAIC,group_by=wndw_ID))+
      geom_line()+
      geom_hline(yintercept=min(df$deltaAIC)+2,lty="dashed",col=2,lwd=1.2)+
      xlab("Date")+
      ylab(expression("\u0394AIC"))+
      theme_bw()+
      theme(plot.margin = unit(c(1,1,3,1), "lines"),
            text = element_text(size=15),
            axis.title = element_text(size=20)))
  Text1 = textGrob("y-1")
  Text2 = textGrob("y")
  Text3 = textGrob("Event", rot=90)
  
  yrange <- max(df$deltaAIC)-min(df$deltaAIC)
  ymin_l <- 0.25 
  ymax_l <- 0.21 
  ymax_a <- 0.0509148 
  ytext_l <- 0.28 
  ytext_a <- 0.0636435 
  
  
  p <- (plot+
          scale_x_continuous(breaks = c(-351,-320,-289,-259,-228,-198,-167,-136,-108,-77,-47,-16),
                             labels = c("J","A","S","O","N","D","J","F","M","A","M","J"))+
          annotation_custom(grob = linesGrob(), xmin = -364, xmax = -364, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -364, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -169, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = Text1,  xmin = -364, xmax = -169, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
          
          annotation_custom(grob = linesGrob(), xmin = -167, xmax = -167, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
          annotate("segment", x=0, y=min(df$deltaAIC)-(ymin_l*yrange), xend=0, yend=min(df$deltaAIC)-(ymax_a*yrange), arrow=arrow(length=unit(0.3, "cm"))) +
          annotation_custom(grob = Text2,  xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
          annotation_custom(grob = Text3,  xmin = 9, xmax = 9, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_a*yrange))+
          coord_cartesian(ylim = c(min(df$deltaAIC), max(df$deltaAIC)), clip="off"))
  
  gt <- ggplot_gtable(ggplot_build(p))
  
  grid.draw(gt) #7*7"
  print(gt)
  return(gt)
}

SW_plot_2y <- function(name){
  #### Sliding Window Plot for 2 year timeframe ####
  df_all <- read.csv(paste0("Results/",name,".csv"))
  dfran <- read.csv(paste0("Results/",name,"_ran.csv"))
  
  df <- df_all[,c("wndw_ID","start","end","deltaAIC","start_ord_ref")]
  df_long <- gather(df, key="side",value="column",2:3)
  df_long$neg_col <- -df_long$column
  
  
  (plot <- ggplot(df_long, aes(neg_col,deltaAIC,group_by=wndw_ID))+
      geom_line()+
      geom_hline(yintercept=min(df$deltaAIC)+2,lty="dashed",col=2,lwd=1.2)+
      xlab("Date")+
      ylab(expression("\u0394AIC"))+
      theme_bw()+
      theme(plot.margin = unit(c(1,1,3,1), "lines"),
            text = element_text(size=15),
            axis.title = element_text(size=20)))
  
  Text1 = textGrob("y-1")
  Text2 = textGrob("y")
  Text3 = textGrob("Event", rot=90)
  Text4 = textGrob("y-2")
  
  yrange <- max(df$deltaAIC)-min(df$deltaAIC)
  ymin_l <- 0.25
  ymax_l <- 0.21 
  ymax_a <- 0.0509148 
  ytext_l <- 0.28 
  ytext_a <- 0.0636435 
  
  
  p <- (plot+
          scale_x_continuous(breaks = c(-717,-686,-655,-625,-594,-564,-533,-503,-474,-443,-413,-382,-352,-321,-290,-260,-229,-199,-168,-137,-109,-78,-48,-17),                               
                             labels = c("J","A","S","O","N","D","J","F","M","A","M","J","J","A","S","O","N","D","J","F","M","A","M","J"))+
          
          annotation_custom(grob = linesGrob(), xmin = -730, xmax = -730, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -730, xmax = -534, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -534, xmax = -534, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = Text4,  xmin = -730, xmax = -534, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
          
          annotation_custom(grob = linesGrob(), xmin = -532, xmax = -532, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -532, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
          annotation_custom(grob = linesGrob(), xmin = -169, xmax = -169, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +
          annotation_custom(grob = Text1,  xmin = -532, xmax = -169, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
          
          annotation_custom(grob = linesGrob(), xmin = -167, xmax = -167, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymax_l*yrange)) +           
          annotation_custom(grob = linesGrob(), xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ymin_l*yrange), ymax = min(df$deltaAIC)-(ymin_l*yrange)) +
          annotate("segment", x=0, y=min(df$deltaAIC)-(ymin_l*yrange), xend=0, yend=min(df$deltaAIC)-(ymax_a*yrange), arrow=arrow(length=unit(0.3, "cm"))) +
          annotation_custom(grob = Text2,  xmin = -167, xmax = 0, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_l*yrange))+
          annotation_custom(grob = Text3,  xmin = 16, xmax = 16, ymin = min(df$deltaAIC)-(ytext_l*yrange), ymax = min(df$deltaAIC)-(ytext_a*yrange))+
          coord_cartesian(ylim = c(min(df$deltaAIC), max(df$deltaAIC)), clip="off"))
  
  gt <- ggplot_gtable(ggplot_build(p))
  grid.draw(gt) #7*7"
  
  print(gt)
  return(gt)
}

SW_grid_plot <- function(PN,PD,WN,WD,years,saveas){
  
  if(years==2){
    figPN <- SW_plot_2y(name=PN)
    figPD <- SW_plot_2y(name=PD)
    figWN <- SW_plot_2y(name=WN)
    figWD <- SW_plot_2y(name=WD)
  }
  
  if(years==1){
    figPN <- SW_plot_1y(name=PN)
    figPD <- SW_plot_1y(name=PD)
    figWN <- SW_plot_1y(name=WN)
    figWD <- SW_plot_1y(name=WD)
  }
  
  space <- ggplot() + theme_void()
  
  library(gridExtra)
  library(grid)
  row1 <- grid.arrange(space,figPN,space,figPD,ncol=4,widths=c(0.2,1,0.2,1))
  row2 <- grid.arrange(space,figWN,space,figWD,ncol=4,widths=c(0.2,1,0.2,1))
  
  grDevices::cairo_pdf(width=13,height=10,file=paste0("Results/Figures/",saveas,".pdf"))
  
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
  
  dev.off()
}

SW_grid_plot(PN="P_T_1_N",
             PD="P_T_1_D",
             WN="W_T_1_N2",
             WD="W_T_1_D2",
             years=1,
             saveas="Temp_1y")

SW_grid_plot(PN="P_T_2_N",
             PD="P_T_2_D",
             WN="W_T_2_N2",
             WD="W_T_2_D2",
             years=2,
             saveas="Temp_2y")

SW_grid_plot(PN="P_Rsum_1_N",
             PD="P_Rsum_1_D",
             WN="W_Rsum_1_N",
             WD="W_Rsum_1_D",
             years=1,
             saveas="Precip_1y")

SW_grid_plot(PN="P_Rsum_2_N",
             PD="P_Rsum_2_D",
             WN="W_Rsum_2_N",
             WD="W_Rsum_2_D",
             years=2,
             saveas="Precip_2y")

SW_grid_plot(PN="P_W_1_N",
             PD="P_W_1_D",
             WN="W_W_1_N",
             WD="W_W_1_D",
             years=1,
             saveas="WindMn_1y")

SW_grid_plot(PN="P_W_2_N",
             PD="P_W_2_D",
             WN="W_W_2_N",
             WD="W_W_2_D",
             years=2,
             saveas="WindMn_2y")

SW_grid_plot(PN="P_Wmax_1_N",
             PD="P_Wmax_1_D",
             WN="W_Wmax_1_N",
             WD="W_Wmax_1_D",
             years=1,
             saveas="WindMx_1y")

SW_grid_plot(PN="P_Wmax_2_N",
             PD="P_Wmax_2_D",
             WN="W_Wmax_2_N",
             WD="W_Wmax_2_D",
             years=2,
             saveas="WindMx_2y")



#### Permutation Histogram #### 

df_PS <- read.csv(paste0("Results/",mods$Name[2],".csv"))
dfran_PS <- read.csv(paste0("Results/",mods$Name[2],"_ran.csv"))
df_PD <- read.csv(paste0("Results/",mods$Name[4],".csv"))
dfran_PD <- read.csv(paste0("Results/",mods$Name[4],"_ran.csv"))
df_WS <- read.csv(paste0("Results/",mods$Name[18],".csv"))
dfran_WS <- read.csv(paste0("Results/",mods$Name[18],"_ran.csv"))
df_WD <- read.csv(paste0("Results/",mods$Name[20],".csv"))
dfran_WD <- read.csv(paste0("Results/",mods$Name[20],"_ran.csv"))  


ran_plot <- function(df,dfran){
  minAIC <- min(df$deltaAIC)
  prob <- ecdf(dfran$deltaAIC)
  ran_LCI <- quantile(prob, probs=c(0.025))
  ran_UCI <- quantile(prob, probs=c(0.975))
  
  plot <- ggplot(dfran, aes(x=deltaAIC)) +
    geom_histogram(color="black", fill="white")+
    geom_vline(xintercept=minAIC,col=1,lwd=1.5)+
    geom_vline(xintercept=ran_LCI,col=2,lty="dashed",lwd=1.5)+
    geom_vline(xintercept=ran_UCI,col=2,lty="dashed",lwd=1.5)+
    theme_bw()+
    xlab(expression("Permutation \u0394AIC"))+
    ylab("Frequency")+
    scale_y_continuous(expand = c(0,0))+
    theme(axis.line = element_line(linewidth = 0.5),
          panel.border = element_blank(),
          panel.grid = element_blank(),
          plot.margin = unit(c(3,1,1,1), "lines"),
          text = element_text(size=15),
          axis.title = element_text(size=20))
  return(plot)
}

PS <- ran_plot(df=df_PS,dfran=dfran_PS)
PD <- ran_plot(df=df_PD,dfran=dfran_PD)
WS <- ran_plot(df=df_WS,dfran=dfran_WS)
WD <- ran_plot(df=df_WD,dfran=dfran_WD)

library(gridExtra)
library(grid)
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


#### Temporal trends in reproductive traits ####

p_null_fixed="OrdinalDate~BirthYear+MotherStatus+MumAge+I(MumAge^2)"
p_null_random="(1|MumCode)+(1|BirthYear)"
p_trait_dat=deer_data

w_null_fixed="BirthWeight~BirthYear+Sex+OrdinalDate+MotherStatus+MumAge+I(MumAge^2)"
w_null_random="(1|MumCode)+(1|BirthYear)"
w_trait_dat=deer_wt_data

p_null_mod <- lmer(paste0(p_null_fixed,"+",p_null_random),data=p_trait_dat, REML=TRUE)
w_null_mod <- lmer(paste0(w_null_fixed,"+",w_null_random),data=w_trait_dat, REML=TRUE)

summary(p_null_mod)
summary(w_null_mod)



#### Duration, AIC and temporal correlation plots ####

t <- read.csv(paste0("Results/P_T_2_D.csv"))
r <- read.csv(paste0("Results/P_Rsum_2_D.csv"))
w <- read.csv(paste0("Results/P_W_2_D.csv"))
wm <- read.csv(paste0("Results/P_Wmax_2_D.csv"))
t$clim <- "Mean Temperature"
r$clim <- "Total Precipitation"
w$clim <- "Mean Wind Speed"
wm$clim <- "Maximum Wind Speed"

durcor <- rbind(t,r,w,wm) 

ggplot(durcor, aes(duration,temporal_cor))+
  geom_point(alpha=0.4,size=0.5)+
  xlab("Window Duration (days)")+
  ylab("Climate:Year Correlation Coefficient")+
  facet_grid(~factor(clim, levels=c("Mean Temperature","Total Precipitation","Mean Wind Speed","Maximum Wind Speed")))+
  theme_bw() #3*6"


AICbyTempCor_PW <- function(p_dtrnd,p_nodtrnd,w_dtrnd,w_nodtrnd,clim){
  p_dt <- read.csv(paste0("Results/",p_dtrnd,".csv"))
  p_nd <- read.csv(paste0("Results/",p_nodtrnd,".csv"))
  w_dt <- read.csv(paste0("Results/",w_dtrnd,".csv"))
  w_nd <- read.csv(paste0("Results/",w_nodtrnd,".csv"))
  
  p_dt <- p_dt[,c("AIC","deltaAIC","temporal_cor","start","end")]
  p_nd <- p_nd[,c("AIC","deltaAIC","temporal_cor","start","end")]
  p_dt$Duration <- as.numeric(p_dt$end-p_dt$start+1)
  p_nd$Duration <- as.numeric(p_nd$end-p_nd$start+1)
  p_dt$frmwk <- "Detrended Sliding Window"
  p_nd$frmwk <- "Standard Sliding Window"
  p_dt$trait <- "Parturition Date"
  p_nd$trait <- "Parturition Date"
  
  p_nullAICnd <- p_nd$AIC[1]-p_nd$deltaAIC[1]
  p_dt$AICdif <- p_dt$AIC-p_nullAICnd
  p_nd$AICdif <- p_nd$deltaAIC
  
  w_dt <- w_dt[,c("AIC","deltaAIC","temporal_cor","start","end")]
  w_nd <- w_nd[,c("AIC","deltaAIC","temporal_cor","start","end")]
  w_dt$Duration <- as.numeric(w_dt$end-w_dt$start+1)
  w_nd$Duration <- as.numeric(w_nd$end-w_nd$start+1)
  w_dt$frmwk <- "Detrended Sliding Window"
  w_nd$frmwk <- "Standard Sliding Window"
  w_dt$trait <- "Birth Weight"
  w_nd$trait <- "Birth Weight"
  
  w_nullAICnd <- w_nd$AIC[1]-w_nd$deltaAIC[1]
  w_dt$AICdif <- w_dt$AIC-w_nullAICnd
  w_nd$AICdif <- w_nd$deltaAIC
  
  dat <- rbind(p_dt,p_nd,w_dt,w_nd)
  dat$frmwk <- factor(dat$frmwk, levels = c("Detrended Sliding Window","Standard Sliding Window"))
  
  
  
  plot1 <- (ggplot()+
              geom_point(data=dat,aes(temporal_cor,AICdif),size=0.3,alpha=0.3)+
              xlab(paste0(clim,":Year Correlation Coefficient"))+
              ylab(expression("\u0394AIC (relative to standard sliding window null)"))+
              guides(col = guide_colourbar(title = "Window \nDuration"))+
              facet_grid(factor(trait, levels=c("Parturition Date","Birth Weight"))~factor(frmwk, levels=c("Standard Sliding Window","Detrended Sliding Window")), scales = "free_y")+ #,scales="free_x"
              theme_bw()+ theme(panel.spacing.y = unit(2.5, "lines"),
                                panel.spacing.x = unit(1, "lines")))#8*6
  return(plot1)
}

AICbyTempCor_PW(p_dtrnd="P_T_2_D",
                p_nodtrnd="P_T_2_N",
                w_dtrnd="W_T_2_D2",
                w_nodtrnd="W_T_2_N2",
                clim="Mean Temperature")#6*5.5"
AICbyTempCor_PW(p_dtrnd="P_Rsum_2_D",
                p_nodtrnd="P_Rsum_2_N",
                w_dtrnd="W_Rsum_2_D",
                w_nodtrnd="W_Rsum_2_N",
                clim="Total Precipitation")
AICbyTempCor_PW(p_dtrnd="P_W_2_D",
                p_nodtrnd="P_W_2_N",
                w_dtrnd="W_W_2_D",
                w_nodtrnd="W_W_2_N",
                clim="Mean Wind Speed")
AICbyTempCor_PW(p_dtrnd="P_Wmax_2_D",
                p_nodtrnd="P_Wmax_2_N",
                w_dtrnd="W_Wmax_2_D",
                w_nodtrnd="W_Wmax_2_N",
                clim="Max. Wind Speed")

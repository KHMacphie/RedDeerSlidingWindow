#rm(list=ls())

library(lme4)

comppath <- ""
source(paste0(comppath,"DataFiles.R"))

###########################################
#### Sliding window - Cross validation ####
###########################################

#### Windows to be tested ####

#Sliding window components - adjusted from sliding window functions
from=168 #ordinal date working back from
ndays=730 #period to select windows from
trait_year=deer_data$BirthYear
clim_year=clim_data$Year
clim_orddate=clim_data$OrdinalDate
clim_clim=clim_data$TempGrid

# make temp data wide- row for each year, days backwards from the start date ("from")
yrs <- min(trait_year):max(trait_year)
clim <- data.frame(matrix(NA,nrow=length(yrs),ncol=ndays))

for(i in 1:length(yrs)){
  X <- which((clim_year==yrs[i])&(clim_orddate==from)==T)
  clim[i,] <- clim_clim[X:(X-ndays+1)]
  rm(X)
}

clim$yr <- yrs

## dataframe of windows based on column number
df <- data.frame(start = rep(seq(1,ndays,14),1,each=length(seq(13,ndays,14))))
plus <- rep(seq(13,ndays,14),length(seq(1,ndays,14)))
df$end <- df$start+plus
df <- df[-which((df$end>ndays)==T),]
df$start_ord_ref <- from-df$start+1
df$duration <- df$end-df$start+1
df$wndw_ID <- paste0("day_",df$start_ord_ref,"_for_",df$duration)


#### Leave-N-Year-Out cross validation function

LNYO_CV <- function(n_remove, trait_dat, clim, 
                    response, null_fixed, null_random, clim_metric, df_sw){
  ## null model for comparison
  yr_dat_null <- dplyr::summarise(group_by(trait_dat, BirthYear),
                                  yr_n=n(),
                                  mn_pd=mean(OrdinalDate,na.rm=T),
                                  mse=NA)
  
  n_repeat=nrow(yr_dat_null)/n_remove
  yr_dat_null$rem_round <- sample(rep(1:n_repeat,n_remove),replace=F)
  
  
  store <- pmatch(trait_dat$BirthYear,clim$yr,duplicates.ok = T)
  
  for(i in 1:n_repeat){
    rem_yrs <- yr_dat_null$BirthYear[which(yr_dat_null$rem_round==i)]
    trait_dat_red <- trait_dat[-which(trait_dat$BirthYear %in% rem_yrs),] # removing years to be estimated from model
    
    mod <- lmer(paste0(response,"~",null_fixed,"+",null_random),data=trait_dat_red, REML=FALSE) #run model
    
    mod_mat <- as.data.frame(model.matrix(as.formula(paste0("~",null_fixed)), trait_dat)) #model matrix
    mod_mat$y <- trait_dat[,which(colnames(trait_dat)==response)] # bring in response from data
    mod_mat$BirthYear <- trait_dat$BirthYear
    mod_mat_yr <- mod_mat[which(mod_mat$BirthYear %in% rem_yrs),] #reduce to the years removed
    
    mod_mat_yr$y_hat <- (as.matrix(mod_mat_yr[,1:length(fixef(mod))]) %*% as.vector(fixef(mod)))[,1] #predicted response for removed data points
    
    mod_mat_yr$error_sq <- (mod_mat_yr$y-mod_mat_yr$y_hat)^2 #squared error for each row
    
    an_mse <- dplyr::summarise(group_by(mod_mat_yr,BirthYear),
                               mse=mean(error_sq))
    
    yr_dat_null$mse <- ifelse(!is.na(pmatch(yr_dat_null$BirthYear, an_mse$BirthYear)),an_mse$mse[pmatch(yr_dat_null$BirthYear, an_mse$BirthYear)],yr_dat_null$mse)
    
    rm(mod,mod_mat,mod_mat_yr,trait_dat_red,an_mse)
  }
  
  null_mse <- mean(yr_dat_null$mse) # average among years
  null_mse_sd <- sd(yr_dat_null$mse) # standard deviaiton among years
  
  ## progress bar for sliding window
  pb <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                       max = nrow(df), # Maximum value of the progress bar
                       style = 3,    # Progress bar style (also available style = 1 and style = 2)
                       width = 50,   # Progress bar width. Defaults to getOption("width")
                       char = "|")   # Character used to create the bar
  
  ## sliding window  
  
  yr_dat <- dplyr::summarise(group_by(trait_dat, BirthYear),
                             yr_n=n(),
                             mn_pd=mean(OrdinalDate,na.rm=T))
  
  df_sw <- df
  system.time(for(j in 1:nrow(df_sw)){
    clim_var <- apply(clim[,(df_sw$start[j]:df_sw$end[j])],1,clim_metric) # temperature for given window
    trait_dat$clim_var <- clim_var[store] # brought into trait dataset
    
    yr_dat$mse <- NA
    
    for(i in 1:n_repeat){
      rem_yrs <- yr_dat_null$BirthYear[which(yr_dat_null$rem_round==i)]
      trait_dat_red <- trait_dat[-which(trait_dat$BirthYear %in% rem_yrs),] #reduce data set
      
      mod <- lmer(paste0(response,"~",null_fixed,"+ clim_var +",null_random),data=trait_dat_red, REML=FALSE) # run model
      
      mod_mat <- as.data.frame(model.matrix(as.formula(paste0("~",null_fixed,"+ clim_var")), trait_dat)) # model matrix
      mod_mat$y <- trait_dat[,which(colnames(trait_dat)==response)] #bring in response from data
      mod_mat$BirthYear <- trait_dat$BirthYear
      mod_mat_yr <- mod_mat[which(mod_mat$BirthYear %in% rem_yrs),] #reduce to the year removed 
      
      mod_mat_yr$y_hat <- (as.matrix(mod_mat_yr[,1:length(fixef(mod))]) %*% as.vector(fixef(mod)))[,1] #predicted response for removed data points
      
      mod_mat_yr$error_sq <- (mod_mat_yr$y-mod_mat_yr$y_hat)^2 #squared error for each row
      an_mse <- dplyr::summarise(group_by(mod_mat_yr,BirthYear),
                                 mse=mean(error_sq))
      
      yr_dat$mse <- ifelse(!is.na(pmatch(yr_dat$BirthYear, an_mse$BirthYear)),an_mse$mse[pmatch(yr_dat$BirthYear, an_mse$BirthYear)],yr_dat$mse)
      #yr_dat$mse[i] <- mean(mod_mat_yr$error_sq) # mean squared error from removing and estimating that year
      
      rm(mod_mat,mod,mod_mat_yr,trait_dat_red,an_mse)
      
    }
    
    df_sw$mse_mn[j] <- mean(yr_dat$mse) # mean MSE among years for that temperature window
    df_sw$mse_sd[j] <- sd(yr_dat$mse) # sd of MSE among years for that temperature window
    
    yr_dat$mse <- NULL
    
    setTxtProgressBar(pb, j)
  }) 
  
  return(list(df_sw,null_mse,null_mse_sd))
  
}


#### Leave-N-Year-Out cross validation - Permutation function ####

LNYO_CV_Ran <- function(n_rep, n_remove, trait_dat, clim, 
                        response, null_fixed, null_random, clim_metric, df_sw){
  LNYO_ran <- data.frame(matrix(ncol=2,nrow=n_rep))
  colnames(LNYO_ran) <- c("minMSE","nullMSE")
  clim_p_wt <- clim
  clim_p_wt$orig_yr <- clim$yr
  for(i in 1:n_rep){
    clim_p_wt$yr <- sample(clim_p_wt$orig_yr)
    LNYO_p <- LNYO_CV(n_remove=n_remove, 
                      trait=trait_dat, 
                      clim=clim_p_wt, 
                      response=response,
                      null_fixed=null_fixed,
                      null_random=null_random,
                      clim_metric=clim_metric, 
                      df_sw=df_sw)
    LNYO_ran$minMSE[i] <- min(LNYO_p[[1]]$mse_mn) 
    LNYO_ran$nullMSE[i] <- LNYO_p[[2]] 
  rm(LNYO_p)
  print(paste(i,"in",n_rep))
  
  }
  
  return(LNYO_ran)
}



#### Results / Plots ####


CV_SW_plot <- function(sw,sw_null){
  df <- sw[,c("wndw_ID","start","end","mse_mn","start_ord_ref")]
  df_long <- gather(df, key="side",value="column",2:3)
  df_long$neg_col <- -df_long$column
  df_long$mse_mn_cnt <- df_long$mse_mn-sw_null
  #Plot of MSE for each window, blue point shows null model (no temperature) MSE
  plot <- ggplot(df_long, aes(neg_col,mse_mn_cnt,group_by=wndw_ID))+
    geom_line()+
    xlab("Date")+
    ylab(expression("\u0394MSE"))+
    scale_x_continuous(breaks = c(-717,-686,-655,-625,-594,-564,-533,-503,-474,-443,-413,-382,-352,-321,-290,-260,-229,-199,-168,-137,-109,-78,-48,-17),
                       labels = c("J","A","S","O","N","D","J","F","M","A","M","J","J","A","S","O","N","D","J","F","M","A","M","J"))+
    #geom_point(aes(x=-750, y=sw_null[[2]]), colour="blue",size=3)+
    theme_bw()+
    #ylim(-1.8,3.2)+
    #ggtitle(title)+
    theme(plot.margin = unit(c(1,1,1,1), "lines"),
          text = element_text(size=15),
          axis.title = element_text(size=20))
  return(plot)
}


CV_ran_plot <- function(df,dfran,sw_null){
  minAIC <- min(df$mse_mn-sw_null)
  prob <- ecdf(dfran$minMSE-dfran$nullMSE)
  ran_LCI <- quantile(prob, probs=c(0.025))
  ran_UCI <- quantile(prob, probs=c(0.975))
  
  plot <- ggplot(dfran, aes(x=(minMSE-nullMSE))) +
    geom_histogram(color="black", fill="white")+
    geom_vline(xintercept=minAIC,col=1,lwd=1.5)+
    geom_vline(xintercept=ran_LCI,col=2,lty="dashed",lwd=1.5)+
    geom_vline(xintercept=ran_UCI,col=2,lty="dashed",lwd=1.5)+
    theme_bw()+
    xlab(expression("Permutation \u0394MSE"))+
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